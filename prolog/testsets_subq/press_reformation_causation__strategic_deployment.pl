% ============================================================================
% CONSTRAINT STORY: press_reformation_causation__strategic_deployment
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causation__strategic_deployment, []).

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
 *   constraint_id: press_reformation_causation__strategic_deployment
 *   human_readable: Print-Mediated Reformation Deployment Regime (1517-1562)
 *   domain: history/technology/religion/media
 *
 * SUMMARY:
 *   This story is one reading of the kernel press_reformation_causation: the
 *   strategic_deployment reading holds that movable type was neutral capacity
 *   and that purposeful agents (reformers, printers, princes) deployed it.
 *   The referent is the standing arrangement under contest between 1517 and
 *   the confessional settlement of the 1560s: a print-mediated diffusion
 *   regime in which a movement without a central hierarchy coordinated
 *   doctrine, identity, and action through cheap standardized texts, under
 *   the protection of magistrates who captured the institutional gains.
 *   Sibling readings are technological_determinism and mutual_shaping.
 *   Extractiveness differs across the family because each reading locates
 *   causal force differently: the determinist reading attributes it to the
 *   medium itself, the mutual-shaping reading distributes it across the
 *   co-constitution of medium and agent, and this reading attributes it to
 *   the deployers, whose coordination succeeded and whose gains were captured
 *   unevenly. Within this story the arrangement is claimed as tangled rope: a
 *   real coordination function (shared vernacular text, distribution,
 *   translation standards) fused with asymmetric extraction (printer margins,
 *   princely confiscation, and the suppression of the radicals and peasants
 *   who took the deployment's logic further than its sponsors). The claim is
 *   the reading's own; the metrics describe what the arrangement did.
 *
 * KEY AGENTS:
 *   - magisterial_reformers: Agenda setter and beneficiary (organized/constrained) - set doctrine, supply copy, gain office and authority
 *   - reformist_printers: Commercial beneficiary (moderate/constrained) - own presses and distribution, profit from controversy, depend on privilege
 *   - territorial_princes: Agenda setter and beneficiary (institutional/mobile) - grant privileges, enforce confession, capture ecclesiastical property and jurisdiction
 *   - imperial_censorship_authorities: Co-administrator and loser (institutional/constrained) - issue privileges and bans they cannot enforce
 *   - catholic_ecclesiastical_establishment: Primary target (institutional/constrained) - loses textual monopoly, revenue, and jurisdiction
 *   - radical_reformers: Target (powerless/trapped) - extend the deployment's logic, are suppressed by both confessions
 *   - peasant_households: Target (powerless/trapped) - bear tithes and war, are crushed after 1525
 *   - vernacular_readership: Beneficiary (moderate/constrained) - gain direct textual access, pay for it, live under enforced confession
 *   - irenic_humanists: Excluded voice (moderate/constrained) - benefit from print, are squeezed out of the settlement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causation__strategic_deployment, 0.58).
domain_priors:suppression_score(press_reformation_causation__strategic_deployment, 0.62).
domain_priors:theater_ratio(press_reformation_causation__strategic_deployment, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causation__strategic_deployment, extractiveness, 0.58).
narrative_ontology:constraint_metric(press_reformation_causation__strategic_deployment, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(press_reformation_causation__strategic_deployment, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causation__strategic_deployment, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(press_reformation_causation__strategic_deployment, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causation__strategic_deployment, tangled_rope).
narrative_ontology:human_readable(press_reformation_causation__strategic_deployment, "Print-Mediated Reformation Deployment Regime (1517-1562)").
narrative_ontology:topic_domain(press_reformation_causation__strategic_deployment, "history/technology/religion/media").

domain_priors:requires_active_enforcement(press_reformation_causation__strategic_deployment).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causation__strategic_deployment, 'f2fa744a-1403-4908-80d6-eb9205d5e44c').
narrative_ontology:cs_kernel_codification('f2fa744a-1403-4908-80d6-eb9205d5e44c', distributed).
narrative_ontology:cs_authority_grounding('f2fa744a-1403-4908-80d6-eb9205d5e44c', distributed).
narrative_ontology:cs_reading_relation('f2fa744a-1403-4908-80d6-eb9205d5e44c', press_reformation_causation__technological_determinism, forecloses).
narrative_ontology:cs_reading_relation('f2fa744a-1403-4908-80d6-eb9205d5e44c', press_reformation_causation__mutual_shaping, coexists_with).
narrative_ontology:cs_axiom('f2fa744a-1403-4908-80d6-eb9205d5e44c', foundational, press_is_neutral_capacity).
narrative_ontology:cs_axiom_status(press_is_neutral_capacity, holdable).
narrative_ontology:cs_axiom_grounding('f2fa744a-1403-4908-80d6-eb9205d5e44c', press_is_neutral_capacity, empirically_contingent).
narrative_ontology:cs_axiom('f2fa744a-1403-4908-80d6-eb9205d5e44c', foundational, agency_is_causally_upstream).
narrative_ontology:cs_axiom_status(agency_is_causally_upstream, holdable).
narrative_ontology:cs_axiom_grounding('f2fa744a-1403-4908-80d6-eb9205d5e44c', agency_is_causally_upstream, empirically_contingent).
narrative_ontology:cs_reference_frame('f2fa744a-1403-4908-80d6-eb9205d5e44c', press_as_instrumental_capacity).
narrative_ontology:cs_drift_state('f2fa744a-1403-4908-80d6-eb9205d5e44c', contemporary_media_history, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('f2fa744a-1403-4908-80d6-eb9205d5e44c', '').
narrative_ontology:cs_kernel_id(press_reformation_causation__strategic_deployment, press_reformation_causation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causation__strategic_deployment, magisterial_reformers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__strategic_deployment, reformist_printers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__strategic_deployment, territorial_princes).
narrative_ontology:constraint_beneficiary(press_reformation_causation__strategic_deployment, vernacular_readership).
narrative_ontology:constraint_victim(press_reformation_causation__strategic_deployment, catholic_ecclesiastical_establishment).
narrative_ontology:constraint_victim(press_reformation_causation__strategic_deployment, radical_reformers).
narrative_ontology:constraint_victim(press_reformation_causation__strategic_deployment, peasant_households).
narrative_ontology:constraint_vindicates(press_reformation_causation__strategic_deployment, sola_scriptura_principle).
narrative_ontology:constraint_vindicates(press_reformation_causation__strategic_deployment, lay_interpretive_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the presses of Wittenberg, Basel, Strasbourg, and Augsburg that produce Luther's tracts, the September Testament, hymnals, and catechisms. They hold municipal or imperial privileges, carry the capital risk of editions running to thousands of copies, and profit when a controversy sells. Their trade depends on a magistrate who will shield them from censorship; their alternatives are to move to another city, print safe devotional or humanist works, or go bankrupt on unsold stock. They own the machinery and the distribution network, but not the doctrine.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, reformist_printers, beneficiary,
    moderate, biographical, constrained, regional).

% Write, preach, translate, and organize: Luther, Melanchthon, Bugenhagen, and their urban allies. They set the doctrinal agenda and supply copy to the printers, and they collect offices, stipends, and authority as new church ordinances are installed. They depend on a prince's protection, which limits how far they can press against that prince's interests, and they can move between sympathetic cities but not safely into Catholic jurisdictions.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, magisterial_reformers, agenda_setter,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causation__strategic_deployment, magisterial_reformers, beneficiary).

% Grant printing privileges, protect or expel printers, issue church ordinances, and sequester or confiscate monastic and ecclesiastical property. They weigh confessions against jurisdiction and revenue, and they enforce the chosen settlement inside their territories. Their options are wide because they hold the coercive apparatus, and their horizon is dynastic.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, territorial_princes, agenda_setter,
    institutional, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causation__strategic_deployment, territorial_princes, beneficiary).

% Administer imperial printing privileges and the censorship machinery behind the Edict of Worms: they ban heretical books, prosecute printers and booksellers, and exhort princes to enforce. They can issue mandates but cannot enforce them over unwilling territories, and their authority erodes as the network they police grows. They bear the cost of failed enforcement and of the Empire's religious division.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, imperial_censorship_authorities, agenda_setter,
    institutional, generational, constrained, continental).

% Holds the benefices, the Latin textual monopoly, the universities, and the preaching office that the deployment attacks. It loses revenue, jurisdiction, and personnel wherever a territory turns, and it answers with its own presses, controversy, and censorship. Conceding the vernacular principle would undercut the institutional order it embodies, so it fights, and it remains bound to that order even as the order erodes.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, catholic_ecclesiastical_establishment, payer,
    institutional, civilizational, constrained, continental).

% Take the deployment's logic further than its sponsors: Muntzer, Karlstadt, the Zwickau prophets, Anabaptists, spiritualists. They print at the margins, are expelled, executed, or driven underground, and after 1525 are suppressed by Protestant and Catholic authorities alike. They have little power, no safe exit, and short horizons; the market for their pamphlets is closed by the same settlement that protects the magisterial presses.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, radical_reformers, payer,
    powerless, immediate, trapped, regional).

% Bear tithes, dues, and war. They hear the vernacular preaching, join the 1524-25 risings with their own grievances, and are crushed; Luther's own tract endorses their killing. Their options are to submit, flee, or revolt, and the deployment's costs land on them while its gains pass upward.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, peasant_households, payer,
    powerless, immediate, trapped, local).

% Urban literate artisans, merchants, and some women buy cheap quarto pamphlets and vernacular scripture. They gain direct access to the text and a new public identity, but they pay for the books, live under whatever confession the territory enforces, and can read only what printers and magistrates allow to be printed. Their exit is to read what is available or to move.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, vernacular_readership, beneficiary,
    moderate, biographical, constrained, regional).

% Erasmus and the moderates who welcomed reform of abuses but deplored the pamphlet war. They benefit from print and from the humanist textual program, yet they are squeezed out as both confessions harden and are not among the options recognized in the 1555 settlement. They can keep writing for a shrinking audience or relocate.
narrative_ontology:constraint_stakeholder(press_reformation_causation__strategic_deployment, irenic_humanists, excluded,
    moderate, biographical, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causation__strategic_deployment, territorial_princes).
narrative_ontology:fixing_cost_class(press_reformation_causation__strategic_deployment, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizing and distributing contested texts across dozens of jurisdictions, so that a movement without a central hierarchy could coordinate doctrine, identity, and collective action; matching capital-intensive print production to reliable demand; and giving literate laypeople direct access to vernacular argument and scripture.
% TRANSFER_FUNCTION: Moves money (book and Bible sales, and the devotional giving they displaced), jurisdiction (ecclesiastical property, appointments, tithe authority, and court authority to territorial princes), and interpretive authority (from a Latin clerical monopoly to lay readers, printers, and preachers). The net flow runs from benefice-holders and tithe payers toward printers, princes, and urban elites.
% ABSENT_VOICES: The illiterate rural majority, women barred from press and pulpit, and Catholic theologians silenced inside Protestant territories would object that a movement claiming scripture alone handed interpretive power to those who owned presses and to the princes who licensed them. After 1525 the radical voices were physically absent from the conversation, executed, exiled, or driven underground.
% DISAPPEARANCE_RATIONALE: If the print-mediated deployment vanished overnight in 1520, preaching would continue, but the shared German text, the hymnal, the cross-territorial pamphlet public, and the printers' capital would be gone; the movement would likely have remained an academic dispute or fragmented into local heresies. The princes' confiscation program relied on printed justifications for its legitimacy, and the Catholic establishment would not have had to build a censorship apparatus. The confessionally partitioned Empire of 1555 exists in its particular form because of this arrangement.
% FOUNDING_PROBLEM: Latin Christendom had a genuine access and coordination problem: a clerical monopoly over scripture and an expensive penitential economy made lay religious knowledge costly and made dispute resolution hierarchical. At the same moment cheap standardized reproduction became available, a contested theological claim needed distribution.
% FOUNDING_PROBLEM_CORROBORATION: Printers and reformers attest that the problem was live and that the deployment was necessary, citing the market for vernacular texts and pastoral need. The Catholic establishment and the imperial authorities attest that the problem was a pretext and that the deployment manufactured division. The radical reformers attest that the magisterial settlement abandoned the founding problem once property and jurisdiction were secured. Outside the benefiting parties, printers' account books, municipal records, and the records of the confiscations corroborate that commercial demand and princely revenue, not only doctrine, drove production.
narrative_ontology:disappearance_verdict(press_reformation_causation__strategic_deployment, world_rearranges).
narrative_ontology:founding_problem_status(press_reformation_causation__strategic_deployment, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causation__strategic_deployment, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causation__strategic_deployment, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causation__strategic_deployment, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causation__strategic_deployment_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(press_reformation_causation__strategic_deployment, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(press_reformation_causation__strategic_deployment_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 at the interval's end: the arrangement produced real coordination (a common German text, a distribution network, a movement coordinating across jurisdictions), but the surplus from that coordination accrued unevenly and the enforcement that held it was paid for by people who did not choose it. Suppression is 0.62 because persistence rested on active coercion throughout: imperial bans, municipal prosecutions, executions of printers and radicals, the crushing of the 1525 risings, and after 1555 the enforcement of confessional uniformity by both confessions. Theater is low (0.22) because press activity was functional rather than ceremonial: pamphlets moved doctrine and mobilization; the ratio rises slowly as the confessional states harden and more print goes to boundary maintenance than to coordination. Accessibility collapse is 0.45: oral preaching, manuscript circulation, and Catholic print remained available, so alternatives never fully closed. Resistance is 0.55: the ecclesiastical establishment, the imperial authorities, and the radicals all resisted, and the resistance was defeated rather than absorbed. Coordination type is declared as information_standard because the press's primary coordination function is textual standardization, with identity and resource coordination riding on top of it. The measurement grid is shared across all three tracked metrics, so every examined time point carries a value for each metric.
 *
 * PERSPECTIVAL GAP:
 *   From the reformers' and printers' seats the arrangement is coordination they built and maintain: they solve the problem of distributing a contested argument and are rewarded for it. From the Catholic establishment's seat the same structure is an assault on a functioning order that financed learning, charity, and worship. From the peasant and radical seats the vernacular promise is extended and then withdrawn: the same presses that sold them tracts sold the tracts that justified their suppression. From the princes' seat it is an opportunity to convert a religious dispute into jurisdiction and revenue. The engine computes these per-seat classifications from the declared roles, powers, and exits; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries (magisterial reformers, printers, princes, and the vernacular readership) sit toward the beneficiary end: the constraint subsidizes them with authority, profit, jurisdiction, or textual access. The declared victims (the Catholic establishment, radicals, peasants) sit toward the target end: they pay in property, revenue, liberty, and life. Exit options modulate within each power level: among institutional seats, the princes are mobile (they choose confession and can time their moves) while the Catholic establishment and the imperial authorities are constrained, which is why the same power atom yields different directionality without an override. Among the powerless, radicals and peasants are both trapped, but the radicals' horizon is immediate because exit from the deployment's logic meant execution. No overrides are declared: the structural data already distinguishes the seats sharing a power atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because the arrangement genuinely coordinated something: a movement without a hierarchy could not have standardized a vernacular text or distributed it across dozens of jurisdictions without the press network. Reading it as pure extraction would erase that function and make the founding problem invisible. Reading it as pure coordination would accept the reformers' own account and miss that after 1525 the deployment served princely confession-building and property transfer more than lay access. The tangled rope classification keeps both: the coordination function is real, and the extraction rides on it. The founding problem is contested rather than dead because lay access to scripture in Protestant territories is a real achievement and the confessional coercion that came with it is a real betrayal of the same promise; the parties dispute which one the arrangement is.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which causal structure does the press-Reformation relation actually have: strategic deployment, technological determinism, or mutual shaping?',
    'Comparative case analysis: printing without a Reformation movement (Catholic and humanist print centres producing devotional literature in the same decades) and reform movements without printing (Waldensians, pre-print Hussites), plus counterfactual dating of the vernacular movement against press diffusion.',
    'If agency is not upstream, the directionality of the whole family inverts: the press becomes the agenda setter and the reformers its agents, and the beneficiary structure shifts from printers and princes toward the medium''s own expansion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel commit: this story is the strategic_deployment reading of press_reformation_causation; siblings are technological_determinism and mutual_shaping.').

omega_variable(
    neutral_capacity_assumption,
    'Is the press neutral capacity awaiting purposeful use, or does the medium itself shape what can be said and who can say it?',
    'Book-historical comparison of what printers actually produced under identical technology across confessions (Wittenberg, Cologne, Basel) and attention to format effects (quarto pamphlet versus folio) on who could use the text.',
    'If the medium carries its own affordances, this reading''s foundational axiom is undermined and the constraint moves toward the mutual_shaping sibling; the printer seat would then be a co-constitutor rather than a deployer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(neutral_capacity_assumption, conceptual, 'The reading''s neutrality premise; its failure routes the story to mutual_shaping.').

omega_variable(
    gain_incidence,
    'Did the Reformation''s material gains land with the printers who produced the texts, the princes who confiscated the property, or the reformers who took the offices?',
    'Printing-house ledgers and inventories, records of monastic and ecclesiastical confiscation, and the income records of the new church ordinances.',
    'If printers captured most of the surplus, the receipt surface names a commercial seat and the deployment reads as market-driven; if princes captured it, the deployment is best read as confessional state-building using print, and the receipt surface names an institutional seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_incidence, empirical, 'Where the deployment''s gains actually accrued.').

omega_variable(
    intentionality_of_deployment,
    'Was the deployment a coordinated strategy or a market response in which printers pulled the reformers along?',
    'Correspondence between reformers and printers, contracts, privilege petitions, and print-run data: who commissioned editions, who bore unsold stock, and whether pamphlets followed or preceded doctrinal initiatives.',
    'If printers drove production, the agenda_setter seat shifts from the reformers to the printers and the reading''s agency claim becomes a commercial one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intentionality_of_deployment, empirical, 'Whether agency ran from doctrine to press or from press to doctrine.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causation__strategic_deployment, 1517, 1562).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t1517, press_reformation_causation__strategic_deployment, theater_ratio, 1517, 0.08).
narrative_ontology:measurement(pres_tr_t1520, press_reformation_causation__strategic_deployment, theater_ratio, 1520, 0.1).
narrative_ontology:measurement(pres_tr_t1522, press_reformation_causation__strategic_deployment, theater_ratio, 1522, 0.12).
narrative_ontology:measurement(pres_tr_t1525, press_reformation_causation__strategic_deployment, theater_ratio, 1525, 0.15).
narrative_ontology:measurement(pres_tr_t1530, press_reformation_causation__strategic_deployment, theater_ratio, 1530, 0.17).
narrative_ontology:measurement(pres_tr_t1546, press_reformation_causation__strategic_deployment, theater_ratio, 1546, 0.2).
narrative_ontology:measurement(pres_tr_t1555, press_reformation_causation__strategic_deployment, theater_ratio, 1555, 0.21).
narrative_ontology:measurement(pres_tr_t1562, press_reformation_causation__strategic_deployment, theater_ratio, 1562, 0.22).

% Extraction over time
narrative_ontology:measurement(pres_be_t1517, press_reformation_causation__strategic_deployment, base_extractiveness, 1517, 0.28).
narrative_ontology:measurement(pres_be_t1520, press_reformation_causation__strategic_deployment, base_extractiveness, 1520, 0.38).
narrative_ontology:measurement(pres_be_t1522, press_reformation_causation__strategic_deployment, base_extractiveness, 1522, 0.45).
narrative_ontology:measurement(pres_be_t1525, press_reformation_causation__strategic_deployment, base_extractiveness, 1525, 0.52).
narrative_ontology:measurement(pres_be_t1530, press_reformation_causation__strategic_deployment, base_extractiveness, 1530, 0.51).
narrative_ontology:measurement(pres_be_t1546, press_reformation_causation__strategic_deployment, base_extractiveness, 1546, 0.56).
narrative_ontology:measurement(pres_be_t1555, press_reformation_causation__strategic_deployment, base_extractiveness, 1555, 0.57).
narrative_ontology:measurement(pres_be_t1562, press_reformation_causation__strategic_deployment, base_extractiveness, 1562, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t1517, press_reformation_causation__strategic_deployment, suppression_requirement, 1517, 0.15).
narrative_ontology:measurement(pres_su_t1520, press_reformation_causation__strategic_deployment, suppression_requirement, 1520, 0.45).
narrative_ontology:measurement(pres_su_t1522, press_reformation_causation__strategic_deployment, suppression_requirement, 1522, 0.52).
narrative_ontology:measurement(pres_su_t1525, press_reformation_causation__strategic_deployment, suppression_requirement, 1525, 0.66).
narrative_ontology:measurement(pres_su_t1530, press_reformation_causation__strategic_deployment, suppression_requirement, 1530, 0.56).
narrative_ontology:measurement(pres_su_t1546, press_reformation_causation__strategic_deployment, suppression_requirement, 1546, 0.62).
narrative_ontology:measurement(pres_su_t1555, press_reformation_causation__strategic_deployment, suppression_requirement, 1555, 0.55).
narrative_ontology:measurement(pres_su_t1562, press_reformation_causation__strategic_deployment, suppression_requirement, 1562, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causation__strategic_deployment, information_standard).
narrative_ontology:affects_constraint(press_reformation_causation__strategic_deployment, press_reformation_causation__mutual_shaping).
narrative_ontology:affects_constraint(press_reformation_causation__strategic_deployment, press_reformation_causation__technological_determinism).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the kernel press_reformation_causation: the three readings share the referent (the press-Reformation arrangement) but differ in where they locate causation, and therefore in their extractiveness and beneficiary structure. This reading (strategic_deployment) is linked to its siblings because evidence for one is routinely cited as evidence for another: press-diffusion correlation supports determinism, printer-commercial records support deployment, and format effects support mutual shaping.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
