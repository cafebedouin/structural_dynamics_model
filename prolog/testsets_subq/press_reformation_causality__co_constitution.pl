% ============================================================================
% CONSTRAINT STORY: press_reformation_causality__co_constitution
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causality__co_constitution, []).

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
 *   constraint_id: press_reformation_causality__co_constitution
 *   human_readable: Print Economy and Religious Controversy Circuit (Co-Constitution Reading)
 *   domain: history/technology/religion/media
 *
 * SUMMARY:
 *   This story models the coupled print economy and religious controversy of
 *   Latin Christendom between 1450 and 1560, rather than treating the
 *   printing press as an external cause or the Reformation as a purely
 *   theological event. The co-constitution reading holds that commercial
 *   printing, humanist philology, clerical grievance, and reformist
 *   organization made one another: the market for devotional and polemical
 *   texts helped constitute the controversies that constituted its demand,
 *   and the controversies were bounded by what printers could profitably and
 *   safely produce. The reading does not deny that print enabled or that
 *   actors strategized; it denies that either is prior. The technology
 *   component behaves like enabling infrastructure, while the circuit as a
 *   whole is a hybrid of genuine coordination and asymmetric cost-bearing
 *   that required active enforcement (privileges, edicts, confiscation,
 *   executions, and the repression of the 1525 revolt). The same kernel is
 *   read differently by sibling constraints: technological_determinism
 *   assigns causal priority to the press, and strategic_deployment assigns it
 *   to purposeful reformers and printers. This reading's epsilon is
 *   substantial because material gains concentrated while costs fell on the
 *   unorganized; its suppression is high because the arrangement was held
 *   together by force as well as by demand.
 *
 * KEY AGENTS:
 *   - commercial_printers_and_publishers: commercial hub (organized/constrained) - collects market revenue, bears censorship and capital risk
 *   - magisterial_reformers: doctrinal organizers (organized/constrained) - set the agenda, gain authority and income, depend on printers and magistrates
 *   - secular_princes_and_city_councils: magistrates (powerful/constrained) - license, ban, confiscate, adopt reform
 *   - roman_church_hierarchy: incumbent institution (institutional/constrained) - collects tithes and enforces censorship, loses obedience and property in reforming territories
 *   - humanist_scholars_and_philologists: textual suppliers (moderate/mobile) - gain market and patronage, risk orthodox reaction
 *   - vernacular_lay_readers: reading public (moderate/constrained) - gain vernacular access, bear discipline and costs
 *   - print_workers_and_journeymen: press labor (powerless/constrained) - wages, no control, lose work in raids
 *   - peasants_and_rural_commons: rural payers (powerless/trapped) - tithes, taxes, war, crushed revolt
 *   - radical_reformers_and_anabaptists: suppressed wing (powerless/trapped) - persecuted by all authorities
 *   - women_readers_and_convent_dependents: excluded seats (powerless/constrained) - barred from office, convent property controlled
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causality__co_constitution, 0.62).
domain_priors:suppression_score(press_reformation_causality__co_constitution, 0.65).
domain_priors:theater_ratio(press_reformation_causality__co_constitution, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causality__co_constitution, extractiveness, 0.62).
narrative_ontology:constraint_metric(press_reformation_causality__co_constitution, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(press_reformation_causality__co_constitution, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causality__co_constitution, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(press_reformation_causality__co_constitution, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causality__co_constitution, tangled_rope).
narrative_ontology:human_readable(press_reformation_causality__co_constitution, "Print Economy and Religious Controversy Circuit (Co-Constitution Reading)").
narrative_ontology:topic_domain(press_reformation_causality__co_constitution, "history/technology/religion/media").

domain_priors:requires_active_enforcement(press_reformation_causality__co_constitution).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causality__co_constitution, '4a1dd600-3708-4180-868f-19d96007b8e6').
narrative_ontology:cs_kernel_codification('4a1dd600-3708-4180-868f-19d96007b8e6', distributed).
narrative_ontology:cs_authority_grounding('4a1dd600-3708-4180-868f-19d96007b8e6', distributed).
narrative_ontology:cs_reading_relation('4a1dd600-3708-4180-868f-19d96007b8e6', press_reformation_causality__technological_determinism, forecloses).
narrative_ontology:cs_reading_relation('4a1dd600-3708-4180-868f-19d96007b8e6', press_reformation_causality__strategic_deployment, influences).
narrative_ontology:cs_axiom('4a1dd600-3708-4180-868f-19d96007b8e6', foundational, mutual_constitution_of_medium_and_agency).
narrative_ontology:cs_axiom_status(mutual_constitution_of_medium_and_agency, holdable).
narrative_ontology:cs_axiom_grounding('4a1dd600-3708-4180-868f-19d96007b8e6', mutual_constitution_of_medium_and_agency, empirically_contingent).
narrative_ontology:cs_axiom('4a1dd600-3708-4180-868f-19d96007b8e6', secondary, distributed_causation_without_sovereign_agent).
narrative_ontology:cs_axiom_status(distributed_causation_without_sovereign_agent, holdable).
narrative_ontology:cs_axiom_grounding('4a1dd600-3708-4180-868f-19d96007b8e6', distributed_causation_without_sovereign_agent, empirically_contingent).
narrative_ontology:cs_reference_frame('4a1dd600-3708-4180-868f-19d96007b8e6', print_as_embedded_social_process).
narrative_ontology:cs_drift_state('4a1dd600-3708-4180-868f-19d96007b8e6', digital_media_historiography, gap(revival_pressure, minor, true)).
narrative_ontology:cs_created_at('4a1dd600-3708-4180-868f-19d96007b8e6', '').
narrative_ontology:cs_kernel_id(press_reformation_causality__co_constitution, press_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causality__co_constitution, commercial_printers_and_publishers).
narrative_ontology:constraint_beneficiary(press_reformation_causality__co_constitution, magisterial_reformers).
narrative_ontology:constraint_beneficiary(press_reformation_causality__co_constitution, secular_princes_and_city_councils).
narrative_ontology:constraint_beneficiary(press_reformation_causality__co_constitution, humanist_scholars_and_philologists).
narrative_ontology:constraint_beneficiary(press_reformation_causality__co_constitution, vernacular_lay_readers).
narrative_ontology:constraint_victim(press_reformation_causality__co_constitution, print_workers_and_journeymen).
narrative_ontology:constraint_victim(press_reformation_causality__co_constitution, peasants_and_rural_commons).
narrative_ontology:constraint_victim(press_reformation_causality__co_constitution, radical_reformers_and_anabaptists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(press_reformation_causality__co_constitution, roman_church_hierarchy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own presses, type, paper stock, and capital, and decide what to print from expected sales, patronage, and the risk of confiscation. Devotional works, schoolbooks, indulgences, and polemical bestsellers all compete for the same shops. Controversy creates demand, but privilege disputes, piracy, and prosecution can ruin a house; moving to a safer city is possible but expensive.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, commercial_printers_and_publishers, beneficiary,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__co_constitution, commercial_printers_and_publishers, agenda_setter).

% Preach, write, and organize new churches, and depend on printers to circulate their texts and on magistrates to protect the distribution. They set doctrinal agendas and gain followers, offices, and income, while facing excommunication, imperial ban, and the need to discipline their own radical wing. Recanting would end their public role; fleeing is possible but costly.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, magisterial_reformers, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__co_constitution, magisterial_reformers, beneficiary).

% License or ban presses, grant printing privileges, enforce or ignore imperial edicts, and decide when to adopt reform. Confiscated monastic and ecclesiastical property and expanded jurisdiction flow to them, while war, imperial reprisal, and confessional division are their costs. They cannot leave the imperial order, but they can change policy or side.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, secular_princes_and_city_councils, agenda_setter,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__co_constitution, secular_princes_and_city_councils, beneficiary).

% Collects tithes, benefices, and curial revenues, and controls licensing, censorship, and the sacramental apparatus. Print and polemic erode its monopoly: in reforming territories it loses property and obedience, while elsewhere it tightens discipline and uses print for its own administration. It both draws revenue from and bears losses within the same arrangement.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, roman_church_hierarchy, agenda_setter,
    institutional, civilizational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__co_constitution, roman_church_hierarchy, payer).

% Supply Greek, Hebrew, and Latin texts, editions, and philological tools, and rely on printers and patrons for income. The market for authoritative texts and the demand created by controversy expand their audience, but their critical methods can draw attack from church authorities and reformers alike; Erasmus is pressed from both sides. They can move between universities and cities, though not without risk.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, humanist_scholars_and_philologists, beneficiary,
    moderate, biographical, mobile, continental).

% Gain access to vernacular scripture, catechisms, hymnals, and polemic, and take part in new forms of public argument. They also face confessional discipline, continued tithes, literacy barriers, and the risk of owning prohibited books. What they can read is bounded by what authorities license and what printers find profitable.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, vernacular_lay_readers, beneficiary,
    moderate, biographical, constrained, regional).

% Set type, work presses, and bind books for wages. Polemical printing produces work but little security: wages are low, employment depends on a master's capital and confessional risk, and a raid or a master's flight can end a shop's payroll. They have little say in what is printed or where it goes.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, print_workers_and_journeymen, payer,
    powerless, biographical, constrained, local).

% Bear tithes, rents, and war taxes. Their grievances circulate in print during 1524-25 and the revolt is crushed with tens of thousands killed. Preaching can reduce some clerical dues in places, but also brings new catechisms, discipline, and levies. Land, lords, and confession are fixed around them; leaving is practically impossible.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, peasants_and_rural_commons, payer,
    powerless, biographical, trapped, local).

% Preach a more thorough reform, print short tracts and hymnals, and form gathered congregations. Catholic and Protestant authorities both hunt them: leaders are executed, the Munster experiment is destroyed, and survivors flee or go underground. Their printing is clandestine and their voice is shut out of the settlements that define the era.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, radical_reformers_and_anabaptists, payer,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__co_constitution, radical_reformers_and_anabaptists, excluded).

% Read, write, and occasionally publish, but are barred from pulpits, universities, and clerical office. Convent women face dissolution of their houses or pressure to stay, while household women live under new marital and catechetical discipline. They have things to say about the settlements but are mostly outside the rooms where they are made.
narrative_ontology:constraint_stakeholder(press_reformation_causality__co_constitution, women_readers_and_convent_dependents, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causality__co_constitution, diffuse).
narrative_ontology:fixing_cost_class(press_reformation_causality__co_constitution, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Builds a shared, reproducible textual field across Latin Christendom: standardized scripture and liturgy, humanist editions, and commercial distribution networks that let arguments travel farther than their authors and be compared across regions.
% TRANSFER_FUNCTION: Moves money, labor, and authority: cash from readers, patrons, and ecclesiastical institutions to printers, merchants, and magistrates; legitimacy and obedience from the old Church to reformist preachers and princes; labor from press workers; and the costs of war, tithes, and discipline onto rural households and religious minorities.
% ABSENT_VOICES: The illiterate rural commons, radical preachers suppressed by both sides, and women barred from pulpit and university. They would object that the vernacular gospel arrived with new tithes, catechisms, and patriarchies; they appear as payers or excluded seats but not as negotiators of the settlements.
% DISAPPEARANCE_RATIONALE: If the commercial print-controversy circuit vanished in 1520, Luther's movement would remain a regional theological dispute. Vernacular scripture, pamphlet publics, and confessional churches would form more slowly and differently, and rival reformations would be shaped by other media (sermon networks, manuscript, images).
% FOUNDING_PROBLEM: The late-medieval Church's textual and administrative system generated grievances (indulgence finance, clerical privilege, vernacular inaccessibility) that had no cheap way to circulate or be contested; printing created both a market for devotional and controversial texts and a means for those grievances to become public.
% FOUNDING_PROBLEM_CORROBORATION: Printers and reformers attest the circulation and access problem; Catholic controversialists attest the uncontrolled-controversy problem; book historians and economic historians outside the benefiting parties document the print market's growth independently of theology. No single party attests one unified founding problem.
narrative_ontology:disappearance_verdict(press_reformation_causality__co_constitution, world_rearranges).
narrative_ontology:founding_problem_status(press_reformation_causality__co_constitution, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causality__co_constitution, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causality__co_constitution, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causality__co_constitution, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causality__co_constitution_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(press_reformation_causality__co_constitution, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(press_reformation_causality__co_constitution_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics were authored descriptively, independently of the claimed type. Extractiveness 0.62: the circuit moved real value (print profits, tithes, confiscated property, war levies) and imposed real costs, but it also produced a genuine textual commons and did not govern every dimension of its participants' lives, so it is neither negligible nor total. Suppression 0.65: licensing, imperial bans, book burning, confiscation, executions of printers and heretics, and military crushing of the peasants' revolt are all documented; it is not higher because enforcement was fragmented among cities, princes, and church courts and was routinely evaded by moving presses or smuggling. Theater 0.32: public burnings, polemical spectacle, and licensing formalities grew, but most press activity was functional production. Accessibility collapse 0.45: manuscript, oral, Catholic print, and clandestine alternatives remained available. Resistance 0.60: peasants, radicals, Catholic polemicists, and evading printers all mounted active opposition. The time series use one shared grid (1450, 1470, 1490, 1510, 1517, 1525, 1535, 1560) so no metric is silently backfilled at a point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. A printer experiences the circuit as a risky market with real demand; a reformer experiences it as a providential opening constrained by magistrates; a prince experiences it as revenue and jurisdiction with military risk; a peasant experiences tithes, war, and defeat; a radical experiences a gospel that was preached and then turned into persecution. The Church's seat is structurally dual: it administers the old revenue system and is the target of the new polemic. The engine derives per-seat types from the authored power and exit data, not from the claimed type.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations put printers, reformers, princes, humanists, and literate lay readers nearer the beneficiary pole, modulated by exit: mobile humanists sit lowest, constrained printers and readers higher, powerful princes in between. Victim declarations put press workers, peasants, and radicals nearer the target pole, with trapped peasants and radicals nearest 1.0. The Church hierarchy is deliberately not forced into either array: it collects tithes and administers censorship while losing property and obedience, so its directionality is recorded as an omega rather than an override (an override is keyed by power atom and would assert a precision the evidence does not support).
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview prevents two mislabelings. Pure coordination would predict a world_unchanged disappearance verdict and a live founding problem attested by all parties; pure extraction would predict a dead founding problem and a purely coercive persistence. Instead the founding problem is contested (access and circulation versus uncontrolled controversy) and the disappearance verdict is world_rearranges: the arrangements built around the circuit would reorganize, but the circuit itself persisted by adapting to confessional and commercial demands. That is the hybrid the tangled_rope claim describes, and the mismatch consumer reads status and verdict, not the flattering origin story. The diffuse-gain and prohibitive-fix receipt entries record that no single seat captures the gains while incumbents have strong stakes in maintaining the arrangement; they are not read here as inertia, since multiple seats actively profit and enforce.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_placement,
    'Which causal account of the Reformation print record is structurally correct: autonomous technology (technological_determinism), strategic deployment by reformers and printers (strategic_deployment), or mutual constitution (this reading)?',
    'Sequence analysis of print output against controversy intensity across regions; counterfactual cases where print was absent, delayed, or controlled; comparison of where printers acted before, during, and after theological initiative.',
    'Adopting technological_determinism would make the technology seat a near-immovable enabler with little extraction from it; adopting strategic_deployment would concentrate directionality on intentional authors and printers; co-constitution keeps distributed extraction across printers, reformers, magistrates, and the Church.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_placement, conceptual, 'Kernel-level contest: this story is the co_constitution reading of press_reformation_causality.').

omega_variable(
    press_necessity_counterfactual,
    'Was print a necessary condition for the Reformation''s spread and survival, or only an accelerant?',
    'Compare movements with and without print: Hussites in Bohemia, Waldensians, Lollards in England, plus regional variation in press availability and suppression.',
    'If print was not necessary, the technology seat''s structural power drops and the arrangement is more a controversy-driven market than a medium-driven one; if necessary, the enabling-infrastructure function is stronger and the case for a scaffold component rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(press_necessity_counterfactual, empirical, 'Necessity versus acceleration of the printing press.').

omega_variable(
    gain_capture_distribution,
    'Were the gains of the print-controversy circuit concentrated in one seat (printers, princes, reformers) or distributed across them?',
    'Reconstruct print-shop accounts, book prices, confiscation inventories, and clerical revenues by territory.',
    'A single capturing seat would reclassify the receipt surface from diffuse to that seat and push the story toward capture; distributed gains keep the receipt surface diffuse.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_distribution, empirical, 'Concentration versus diffusion of material gains.').

omega_variable(
    censorship_function_vs_theater,
    'Did censorship actually shape what was printed and read, or was it mostly performative display?',
    'Compare licensed versus unlicensed editions, confiscation rates, reprint locations, and survival of prohibited texts; examine the gap between edicts and enforcement.',
    'If censorship is largely theatrical, suppression is lower and the constraint''s persistence is more market-driven; if effective, suppression and the enforcement requirement rise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(censorship_function_vs_theater, empirical, 'Effectiveness of early modern press censorship.').

omega_variable(
    periodization_boundary,
    'Should the interval be bounded by the print revolution (1450-1560), the Reformation crisis (1517-1555), or the longer confessionalization (1450-1600)?',
    'Sensitivity analysis of metrics across alternative intervals; comparison with established periodizations in book history and Reformation studies.',
    'A narrower interval raises the measured import of print (the press is already mature by 1517); a longer interval includes the post-Reformation consolidation where censorship and confessional identity dominate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(periodization_boundary, conceptual, 'Periodization of the print-Reformation circuit.').

omega_variable(
    church_seat_directionality,
    'Is the Roman Church hierarchy a net beneficiary of the print-controversy circuit (tithes, confessional discipline, print administration) or a net target (lost revenues and authority)?',
    'Aggregate curial and episcopal revenues before and after the Reformation, in reforming and non-reforming territories, and compare with the Church''s use of print for its own administration.',
    'Net beneficiary would set the institutional seat''s directionality toward 0; net target toward 1; a dual seat sits near 0.5. This changes the per-seat classification, not the base extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(church_seat_directionality, empirical, 'Directionality of the Church hierarchy seat.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causality__co_constitution, 1450, 1560).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t1450, press_reformation_causality__co_constitution, theater_ratio, 1450, 0.1).
narrative_ontology:measurement(pres_tr_t1470, press_reformation_causality__co_constitution, theater_ratio, 1470, 0.14).
narrative_ontology:measurement(pres_tr_t1490, press_reformation_causality__co_constitution, theater_ratio, 1490, 0.18).
narrative_ontology:measurement(pres_tr_t1510, press_reformation_causality__co_constitution, theater_ratio, 1510, 0.21).
narrative_ontology:measurement(pres_tr_t1517, press_reformation_causality__co_constitution, theater_ratio, 1517, 0.23).
narrative_ontology:measurement(pres_tr_t1525, press_reformation_causality__co_constitution, theater_ratio, 1525, 0.27).
narrative_ontology:measurement(pres_tr_t1535, press_reformation_causality__co_constitution, theater_ratio, 1535, 0.3).
narrative_ontology:measurement(pres_tr_t1560, press_reformation_causality__co_constitution, theater_ratio, 1560, 0.32).

% Extraction over time
narrative_ontology:measurement(pres_be_t1450, press_reformation_causality__co_constitution, base_extractiveness, 1450, 0.3).
narrative_ontology:measurement(pres_be_t1470, press_reformation_causality__co_constitution, base_extractiveness, 1470, 0.38).
narrative_ontology:measurement(pres_be_t1490, press_reformation_causality__co_constitution, base_extractiveness, 1490, 0.44).
narrative_ontology:measurement(pres_be_t1510, press_reformation_causality__co_constitution, base_extractiveness, 1510, 0.5).
narrative_ontology:measurement(pres_be_t1517, press_reformation_causality__co_constitution, base_extractiveness, 1517, 0.55).
narrative_ontology:measurement(pres_be_t1525, press_reformation_causality__co_constitution, base_extractiveness, 1525, 0.6).
narrative_ontology:measurement(pres_be_t1535, press_reformation_causality__co_constitution, base_extractiveness, 1535, 0.61).
narrative_ontology:measurement(pres_be_t1560, press_reformation_causality__co_constitution, base_extractiveness, 1560, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t1450, press_reformation_causality__co_constitution, suppression_requirement, 1450, 0.12).
narrative_ontology:measurement(pres_su_t1470, press_reformation_causality__co_constitution, suppression_requirement, 1470, 0.18).
narrative_ontology:measurement(pres_su_t1490, press_reformation_causality__co_constitution, suppression_requirement, 1490, 0.26).
narrative_ontology:measurement(pres_su_t1510, press_reformation_causality__co_constitution, suppression_requirement, 1510, 0.34).
narrative_ontology:measurement(pres_su_t1517, press_reformation_causality__co_constitution, suppression_requirement, 1517, 0.38).
narrative_ontology:measurement(pres_su_t1525, press_reformation_causality__co_constitution, suppression_requirement, 1525, 0.52).
narrative_ontology:measurement(pres_su_t1535, press_reformation_causality__co_constitution, suppression_requirement, 1535, 0.62).
narrative_ontology:measurement(pres_su_t1560, press_reformation_causality__co_constitution, suppression_requirement, 1560, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causality__co_constitution, resource_allocation).
narrative_ontology:affects_constraint(press_reformation_causality__co_constitution, press_reformation_causality__technological_determinism).
narrative_ontology:affects_constraint(press_reformation_causality__co_constitution, press_reformation_causality__strategic_deployment).

% DUAL FORMULATION NOTE:
% The kernel press_reformation_causality decomposes into three readings. This story is co_constitution: print economy and religious controversy mutually shaped each other, with no single causal seat. technological_determinism assigns causal priority to the medium; strategic_deployment assigns it to purposeful actors. The epsilon values differ because each reading attributes different shares of the historical outcome to different seats, even though all three describe the same record of editions, sermons, and prosecutions.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
