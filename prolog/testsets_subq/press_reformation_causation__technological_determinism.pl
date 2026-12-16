% ============================================================================
% CONSTRAINT STORY: press_reformation_causation__technological_determinism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causation__technological_determinism, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: press_reformation_causation__technological_determinism
 *   human_readable: Print Reproduction Capacity as Autonomous Cause of the Reformation (Technological Determinist Reading)
 *   domain: history/technology/religion
 *
 * SUMMARY:
 *   The printing press transformed the reproduction of texts in Latin
 *   Christendom after 1450, and within seventy years the movement around
 *   Luther had used it to break the Roman Church's practical monopoly on
 *   scriptural interpretation. This story is the technological-determinist
 *   reading of that causal claim: the press is an autonomous upstream force,
 *   censorship became impossible at scale, and vernacular scripture became
 *   inevitable. On this reading reformers are downstream receivers of a
 *   capacity they did not create, and the Church's resistance, however heavy,
 *   could not restore the monopoly. The reading is authored as one constraint
 *   with one epsilon; the sibling readings are separate constraints linked
 *   through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - magisterial_reformers: beneficiary seat (organized, constrained exit) - receives reach from print, sheltered by princes
 *   - printers_and_publishers: beneficiary seat (organized, constrained exit) - receives the commercial returns, exposed to censors
 *   - roman_church_hierarchy: payer seat (institutional, constrained exit) - loses monopoly, revenue, and jurisdiction
 *   - territorial_princes: agenda_setter seat (powerful, mobile) with beneficiary secondary role - licenses presses and keeps church lands
 *   - vernacular_readership: beneficiary seat (moderate, constrained) - gains direct access to texts, lives under imposed confession
 *   - humanist_philologists: beneficiary seat (moderate, mobile) - multiplies editions, supplies philological grounds
 *   - radical_reformers: payer seat (powerless, trapped) - persecuted by every confession
 *   - peasant_commons: payer seat (powerless, trapped) - bears war, tithes, and coercion
 *   - catholic_vernacular_readers: excluded seat (powerless, constrained) - vernacular access closed by the Index
 *   - book_historians: observer seat (analytical, analytical) - reconstructs the record from outside the confessional seats
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causation__technological_determinism, 0.38).
domain_priors:suppression_score(press_reformation_causation__technological_determinism, 0.46).
domain_priors:theater_ratio(press_reformation_causation__technological_determinism, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, extractiveness, 0.38).
narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, accessibility_collapse, 0.74).
narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causation__technological_determinism, mountain).
narrative_ontology:human_readable(press_reformation_causation__technological_determinism, "Print Reproduction Capacity as Autonomous Cause of the Reformation (Technological Determinist Reading)").
narrative_ontology:topic_domain(press_reformation_causation__technological_determinism, "history/technology/religion").

domain_priors:requires_active_enforcement(press_reformation_causation__technological_determinism).
domain_priors:emerges_naturally(press_reformation_causation__technological_determinism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causation__technological_determinism, '136375d3-ecff-4250-8efa-efe69fcb1ba1').
narrative_ontology:cs_kernel_codification('136375d3-ecff-4250-8efa-efe69fcb1ba1', distributed).
narrative_ontology:cs_authority_grounding('136375d3-ecff-4250-8efa-efe69fcb1ba1', expertise).
narrative_ontology:cs_interpretation_layer_present('136375d3-ecff-4250-8efa-efe69fcb1ba1').
narrative_ontology:cs_reading_relation('136375d3-ecff-4250-8efa-efe69fcb1ba1', press_reformation_causation__strategic_deployment, coexists_with).
narrative_ontology:cs_reading_relation('136375d3-ecff-4250-8efa-efe69fcb1ba1', press_reformation_causation__mutual_shaping, coexists_with).
narrative_ontology:cs_axiom('136375d3-ecff-4250-8efa-efe69fcb1ba1', foundational, causal_primacy_of_reproduction_technology).
narrative_ontology:cs_axiom_status(causal_primacy_of_reproduction_technology, holdable).
narrative_ontology:cs_axiom_grounding('136375d3-ecff-4250-8efa-efe69fcb1ba1', causal_primacy_of_reproduction_technology, empirically_contingent).
narrative_ontology:cs_axiom('136375d3-ecff-4250-8efa-efe69fcb1ba1', secondary, suppression_infeasibility_above_copy_threshold).
narrative_ontology:cs_axiom_status(suppression_infeasibility_above_copy_threshold, holdable).
narrative_ontology:cs_axiom_grounding('136375d3-ecff-4250-8efa-efe69fcb1ba1', suppression_infeasibility_above_copy_threshold, empirically_contingent).
narrative_ontology:cs_reference_frame('136375d3-ecff-4250-8efa-efe69fcb1ba1', press_as_autonomous_cause).
narrative_ontology:cs_drift_state('136375d3-ecff-4250-8efa-efe69fcb1ba1', contemporary_book_history, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('136375d3-ecff-4250-8efa-efe69fcb1ba1', '').
narrative_ontology:cs_kernel_id(press_reformation_causation__technological_determinism, press_reformation_causation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causation__technological_determinism, magisterial_reformers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__technological_determinism, printers_and_publishers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__technological_determinism, vernacular_readership).
narrative_ontology:constraint_beneficiary(press_reformation_causation__technological_determinism, humanist_philologists).
narrative_ontology:constraint_victim(press_reformation_causation__technological_determinism, roman_church_hierarchy).
narrative_ontology:constraint_victim(press_reformation_causation__technological_determinism, radical_reformers).
narrative_ontology:constraint_victim(press_reformation_causation__technological_determinism, peasant_commons).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(press_reformation_causation__technological_determinism, territorial_princes).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the presses and finance editions in Wittenberg, Basel, Strasbourg, Augsburg, and Lyon. Luther's German pamphlets were among the fastest-selling books of the century, and the commercial returns of the boom land with them. They also face seizure of stock, fines, and execution when a book is condemned, so every edition balances market demand against the reach of the censors, and they relocate when a city turns hostile.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, printers_and_publishers, beneficiary,
    organized, biographical, constrained, continental).

% Luther, Melanchthon, Calvin, and their allies. They get from the press what the Church had monopolized: their reading of scripture in front of thousands of readers at once, in German or French, with a stable printed text to argue from. They live under imperial ban and excommunication, and their safety rests on princes who shelter them; a prince can silence them as decisively as a pope, and their authority depends on the printed word continuing to circulate.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, magisterial_reformers, beneficiary,
    organized, biographical, constrained, continental).

% The papacy, curia, bishops, and religious orders. The practical monopoly on scriptural interpretation slips away: a text that once required clerical mediation sits in the hands of merchants and artisans. Revenues, jurisdiction, and moral authority erode across northern Europe. They answer with imprimaturs, the Index, inquisitions, internal reform, and Catholic princes, and the effort is enormous; it holds in some regions and not others.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, roman_church_hierarchy, payer,
    institutional, generational, constrained, continental).

% Electors, dukes, and city councils. They decide whether a territory stays Catholic or becomes Protestant, write the church ordinances, take monastic property, and license the presses. They shelter Luther and also enforce censorship inside their own lands. They can change sides, as princes did through the Schmalkaldic wars, and they keep the church lands either way.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, territorial_princes, agenda_setter,
    powerful, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causation__technological_determinism, territorial_princes, beneficiary).

% Literate merchants, artisans, and townspeople who can now buy scripture and polemic in their own languages. They gain direct access to texts once reserved for clergy and university men, and they form the audience that makes a bestseller of a Bible. They also live under whatever confession their prince imposes, pay for the books, and pay the tithes that follow the settlement.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, vernacular_readership, beneficiary,
    moderate, biographical, constrained, regional).

% Anabaptists, spiritualists, and others who use the same presses to argue for believers' baptism, common property, or direct inspiration. Catholic and Protestant authorities both prosecute them; they are drowned, burned, and expelled. The capacity that freed the magisterial reformers becomes the means by which the new orthodoxies identify and hunt them, and their texts are suppressed by every side.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, radical_reformers, payer,
    powerless, biographical, trapped, regional).

% Rural tenants and laborers. Printed pamphlets circulated during the Peasants' War of 1524-25, and the risings were crushed with tens of thousands killed. They carry the costs of the confessional settlement in tithes, war, and coercion, and they have almost no voice in how the new church structures are written.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, peasant_commons, payer,
    powerless, biographical, trapped, regional).

% Erasmus, Reuchlin, Lefevre, and their students. The press multiplies their critical editions, grammars, and translations; their work on the New Testament gives the reformers philological grounds for attacking the Vulgate. They can move among courts and universities, and several of them disliked the confessional consequences of their own scholarship.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, humanist_philologists, beneficiary,
    moderate, biographical, mobile, continental).

% Catholic laypeople in Italy, Spain, and Portugal who wanted scripture in their own languages. The Index and national censorship closed vernacular Bibles to them for centuries, and their voice is not in the settlement, which is written by princes and theologians on both sides.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, catholic_vernacular_readers, excluded,
    powerless, biographical, constrained, regional).

% Modern historians of print such as Eisenstein, Johns, Pettegree, and MacCulloch. They reconstruct print runs, colophons, and court records from outside the confessional seats and argue over how much causal weight the press carries relative to theology, politics, and contingency.
narrative_ontology:constraint_stakeholder(press_reformation_causation__technological_determinism, book_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causation__technological_determinism, printers_and_publishers).
narrative_ontology:fixing_cost_class(press_reformation_causation__technological_determinism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reproduces identical texts across distance and time at a fraction of scribal cost: a shared scriptural corpus, standardized editions, legal and scientific reference works, and cross-referencing become possible. It solves the fidelity-and-scale problem of manuscript transmission.
% TRANSFER_FUNCTION: Moves interpretive authority from the clergy to whoever owns presses and to lay readers; moves the material rents of text production from scriptoria and the Church to commercial printers; and moves church property and jurisdiction to territorial princes.
% ABSENT_VOICES: Illiterate commoners, who could not read the texts that reconfigured their obligations and who paid for the settlement in tithes and war; Catholic vernacular readers, whose access to scripture in their own languages was closed by the Index; and women, who were active in reading and in reform communities but excluded from the theological and political fora that wrote the settlement.
% DISAPPEARANCE_RATIONALE: If print capacity vanished in 1450, the Reformation would have remained a localized, manuscript-and-preaching movement like the Hussites or Lollards, contained or exterminated by the coalitions that suppressed earlier heresies. The pamphlet economy, the mass vernacular Bible, and the confessional state's need for standardized texts and catechisms would not exist, and the settlement of 1555 would be unimaginable. The Church's monopoly would persist longer and would be contested in other ways.
% FOUNDING_PROBLEM: Latin Christendom needed a reliable, reproducible scriptural text and a way to transmit it; under the manuscript economy, fidelity and scale could only be bought with clerical gatekeeping.
% FOUNDING_PROBLEM_CORROBORATION: Humanists outside the reform camp (Erasmus, Valla) attest the textual-corruption problem; printers' account books and city records attest the commercial demand; Catholic and Protestant authorities both attest the censorship problem by building apparatuses against it. Modern book historians reconstruct the whole from colophons and court records outside the reformers' own testimony. Whether the Church's interpretive mission remains a live answer to the problem is disputed by the parties themselves.
narrative_ontology:disappearance_verdict(press_reformation_causation__technological_determinism, world_rearranges).
narrative_ontology:founding_problem_status(press_reformation_causation__technological_determinism, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causation__technological_determinism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causation__technological_determinism, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causation__technological_determinism, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causation__technological_determinism_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, ExtMetricName, E),
    domain_priors:suppression_score(press_reformation_causation__technological_determinism, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(press_reformation_causation__technological_determinism),
    narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(press_reformation_causation__technological_determinism, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(press_reformation_causation__technological_determinism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claimed type is mountain because that is the determinist reading's structural claim: the press's suppression-defeating property is treated as a law of the medium rather than a policy, and the reading says the outcome was inevitable regardless of who defended the old order. The metrics describe what the record shows: extractiveness 0.38 (the arrangement redistributed authority and income on a large scale but also delivered real gains in textual access); suppression 0.46 (the confessional settlement that print enabled was coercive in both Catholic and Protestant territories); theater 0.52 (censorship was functionally partial - the Index listed books that circulated anyway, while it worked in Spain and Italy); accessibility_collapse 0.74 (once text is cheap to copy, the scribal alternative is not restorable); resistance 0.68 (the Church fought the press with a real apparatus). The measurement series runs on one shared grid so every tracked metric is authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently. Printers and reformers sit near the receiving end: the press pays them in money and in reach. The Roman hierarchy sits near the paying end: it loses jurisdiction and revenue and cannot exit the institution it defends. Radicals and peasants sit at the far paying end: powerless, trapped, and persecuted by every confession. The determinist reading flattens this into a single technological force, but the structural data show a distribution, and the engine computes each seat from its power and exit rather than from the reading's prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared: magisterial_reformers, printers_and_publishers, vernacular_readership, humanist_philologists. Victims declared: roman_church_hierarchy, radical_reformers, peasant_commons. The mapping follows structural position, not sympathy: reformers and printers collect reach and money; the Church bears the loss of monopoly and revenue; radicals and peasants bear the coercive costs of the settlement. The Church is institutional but constrained in exit, which keeps its directionality below the trapped radicals' even though its losses are larger in aggregate.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps the constraint from being mislabeled in either direction. If it were pure coordination, the victims and the enforcement apparatus would be unexplained: the settlement was imposed, and radicals were killed by the authorities the press empowered. If it were pure extraction, the genuine epistemic gains to readers and the real standardization function would be unexplained. The determinist reading's specific risk is different: it presents the constraint as a summit, which would erase both the beneficiaries and the enforcement that the record shows. Keeping the claim and the metrics independent is what lets that divergence be measured rather than argued.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'What does this reading commit to, and what would the sibling readings change structurally?',
    'Compare the three readings'' structural data over the same kernel: this one locates causal weight in the reproduction technology and makes reformers downstream; press_reformation_causation__mutual_shaping relocates cause into a feedback loop between print and reform; press_reformation_causation__strategic_deployment treats the press as neutral capacity and reformers as the causal seat.',
    'If the technology is not autonomous, the mountain claim fails and the constraint becomes a hybrid or a strategy-driven arrangement; the beneficiary structure and extractiveness would shift with it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer frame: this story is the technological_determinism reading of kernel press_reformation_causation; the disagreement with its siblings is located at the causal-primacy axiom and at the autonomy of the technology.').

omega_variable(
    natural_law_vs_constructed_capacity,
    'Is the suppression-defeating property of print a structural fact about copying, or a product of European political fragmentation?',
    'Regional comparison: Spain, Portugal, and Italy had unified royal and ecclesiastical censorship and the Reformation was largely suppressed there; the Holy Roman Empire was fragmented and it was not. Compare press density, censorship capacity, and outcome across regions.',
    'If fragmentation explains the outcome, the determinist reading''s summit claim is false and the constraint classifies as a hybrid with beneficiaries and active enforcement. If copying itself defeats censorship, the mountain claim survives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_capacity, empirical, 'The natural-law versus constructed-capacity ambiguity behind the mountain claim.').

omega_variable(
    causal_sufficiency_of_press,
    'Was the press necessary, sufficient, or merely enabling for the Reformation?',
    'Counterfactual comparison with pre-print mass heresies (Hussites, Lollards), regional press density against Reformation uptake, and print-run data for Luther''s pamphlets.',
    'If the press was necessary but not sufficient, the causal-primacy axiom is overclaimed and the constraint is a hybrid in which the technology enables a settlement that politics and theology chose.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_sufficiency_of_press, empirical, 'Whether the press is the cause of the Reformation or an enabling condition.').

omega_variable(
    vernacular_inevitability,
    'Was vernacular scripture inevitable once the press existed?',
    'Compare pre-Index Catholic vernacular Bibles (Italian, Spanish, German Catholic editions) with their later suppression: if vernacular scripture was printed and then successfully withdrawn for centuries in Catholic regions, its inevitability was contingent on political enforcement.',
    'If not inevitable, the reading''s second mechanism fails, and suppression in Catholic territories must be scored high, moving the story toward a more coercive profile.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(vernacular_inevitability, empirical, 'Whether print made vernacular scripture inevitable or merely possible.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causation__technological_determinism, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t0, press_reformation_causation__technological_determinism, theater_ratio, 0, 0.25).
narrative_ontology:measurement(pres_tr_t30, press_reformation_causation__technological_determinism, theater_ratio, 30, 0.32).
narrative_ontology:measurement(pres_tr_t60, press_reformation_causation__technological_determinism, theater_ratio, 60, 0.38).
narrative_ontology:measurement(pres_tr_t90, press_reformation_causation__technological_determinism, theater_ratio, 90, 0.44).
narrative_ontology:measurement(pres_tr_t120, press_reformation_causation__technological_determinism, theater_ratio, 120, 0.49).
narrative_ontology:measurement(pres_tr_t150, press_reformation_causation__technological_determinism, theater_ratio, 150, 0.52).

% Extraction over time
narrative_ontology:measurement(pres_be_t0, press_reformation_causation__technological_determinism, base_extractiveness, 0, 0.13).
narrative_ontology:measurement(pres_be_t30, press_reformation_causation__technological_determinism, base_extractiveness, 30, 0.19).
narrative_ontology:measurement(pres_be_t60, press_reformation_causation__technological_determinism, base_extractiveness, 60, 0.25).
narrative_ontology:measurement(pres_be_t90, press_reformation_causation__technological_determinism, base_extractiveness, 90, 0.31).
narrative_ontology:measurement(pres_be_t120, press_reformation_causation__technological_determinism, base_extractiveness, 120, 0.35).
narrative_ontology:measurement(pres_be_t150, press_reformation_causation__technological_determinism, base_extractiveness, 150, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t0, press_reformation_causation__technological_determinism, suppression_requirement, 0, 0.16).
narrative_ontology:measurement(pres_su_t30, press_reformation_causation__technological_determinism, suppression_requirement, 30, 0.26).
narrative_ontology:measurement(pres_su_t60, press_reformation_causation__technological_determinism, suppression_requirement, 60, 0.36).
narrative_ontology:measurement(pres_su_t90, press_reformation_causation__technological_determinism, suppression_requirement, 90, 0.46).
narrative_ontology:measurement(pres_su_t120, press_reformation_causation__technological_determinism, suppression_requirement, 120, 0.5).
narrative_ontology:measurement(pres_su_t150, press_reformation_causation__technological_determinism, suppression_requirement, 150, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causation__technological_determinism, information_standard).
narrative_ontology:affects_constraint(press_reformation_causation__technological_determinism, press_reformation_causation__strategic_deployment).
narrative_ontology:affects_constraint(press_reformation_causation__technological_determinism, press_reformation_causation__mutual_shaping).

% DUAL FORMULATION NOTE:
% The press-Reformation causation kernel is decomposed into three readings, each a separate constraint with its own extractiveness and beneficiary structure, linked here as a constraint family. This reading treats print capacity as an autonomous upstream force; the sibling stories give the strategic-deployment and mutual-shaping accounts of the same kernel.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
