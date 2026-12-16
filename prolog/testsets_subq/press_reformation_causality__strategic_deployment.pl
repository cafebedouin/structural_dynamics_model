% ============================================================================
% CONSTRAINT STORY: press_reformation_causality__strategic_deployment
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causality__strategic_deployment, []).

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
 *   constraint_id: press_reformation_causality__strategic_deployment
 *   human_readable: Vernacular Print Alliance of the Early Reformation (strategic deployment reading)
 *   domain: history/technology/religion/media
 *
 * SUMMARY:
 *   This constraint models the early-Reformation print apparatus as an
 *   alliance of reformist theologians and commercial printers, licensed and
 *   later administered by territorial magistrates. It is one reading of the
 *   contested kernel press_reformation_causality: the strategic_deployment
 *   reading holds that agents chose to deploy the technology toward
 *   confessional and commercial ends, rather than that the technology
 *   determined the outcome (technological_determinism) or that technology and
 *   agency co-constituted one another (co_constitution). The reading does not
 *   deny the press's affordances; it locates explanatory weight in the
 *   choices of the people who controlled presses and pulpits. The same
 *   history supports sibling stories with different epsilon: a
 *   press-affordance reading shows low extraction (a coordination standard
 *   nearly free to use), while this reading shows substantial extraction
 *   because the alliance redirected church revenues, sold texts to a paying
 *   public, and used the coercive apparatus of both confessions against those
 *   who took the same principle further. The technology alone is rope-like;
 *   the deployment against the Roman hierarchy is snare-like; the composite
 *   arrangement is tangled rope, which is the type claimed here.
 *
 * KEY AGENTS:
 *   - reformist_theologians: content producers and doctrinal agenda setters (moderate/constrained)
 *   - printer_publishers: commercial operators and beneficiaries (moderate/constrained)
 *   - print_shop_journeymen: labor force bearing costs without profit share (powerless/trapped)
 *   - territorial_princes_magistrates: enforcement arm and largest material beneficiaries (institutional/mobile)
 *   - roman_church_hierarchy: institutional target losing revenues and interpretive monopoly (institutional/constrained)
 *   - lay_tithepaying_public: buyers of texts and bearers of tithes and war (powerless/constrained)
 *   - radical_reformers: excluded and persecuted within the movement (powerless/trapped)
 *   - episcopal_and_imperial_censors: counter-enforcement apparatus (institutional/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causality__strategic_deployment, 0.6).
domain_priors:suppression_score(press_reformation_causality__strategic_deployment, 0.64).
domain_priors:theater_ratio(press_reformation_causality__strategic_deployment, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causality__strategic_deployment, extractiveness, 0.6).
narrative_ontology:constraint_metric(press_reformation_causality__strategic_deployment, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(press_reformation_causality__strategic_deployment, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causality__strategic_deployment, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(press_reformation_causality__strategic_deployment, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causality__strategic_deployment, tangled_rope).
narrative_ontology:human_readable(press_reformation_causality__strategic_deployment, "Vernacular Print Alliance of the Early Reformation (strategic deployment reading)").
narrative_ontology:topic_domain(press_reformation_causality__strategic_deployment, "history/technology/religion/media").

domain_priors:requires_active_enforcement(press_reformation_causality__strategic_deployment).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causality__strategic_deployment, 'cca55951-e777-4545-9544-18f87defc05e').
narrative_ontology:cs_kernel_codification('cca55951-e777-4545-9544-18f87defc05e', fixed_text).
narrative_ontology:cs_authority_grounding('cca55951-e777-4545-9544-18f87defc05e', distributed).
narrative_ontology:cs_reading_relation('cca55951-e777-4545-9544-18f87defc05e', press_reformation_causality__technological_determinism, coexists_with).
narrative_ontology:cs_reading_relation('cca55951-e777-4545-9544-18f87defc05e', press_reformation_causality__co_constitution, influences).
narrative_ontology:cs_axiom('cca55951-e777-4545-9544-18f87defc05e', foundational, strategic_agency_is_causally_decisive).
narrative_ontology:cs_axiom_status(strategic_agency_is_causally_decisive, holdable).
narrative_ontology:cs_axiom_grounding('cca55951-e777-4545-9544-18f87defc05e', strategic_agency_is_causally_decisive, empirically_contingent).
narrative_ontology:cs_axiom('cca55951-e777-4545-9544-18f87defc05e', foundational, commercial_and_confessional_goals_jointly_pursued).
narrative_ontology:cs_axiom_status(commercial_and_confessional_goals_jointly_pursued, holdable).
narrative_ontology:cs_axiom_grounding('cca55951-e777-4545-9544-18f87defc05e', commercial_and_confessional_goals_jointly_pursued, instrumental).
narrative_ontology:cs_reference_frame('cca55951-e777-4545-9544-18f87defc05e', print_as_instrumental_coordination).
narrative_ontology:cs_drift_state('cca55951-e777-4545-9544-18f87defc05e', contemporary_media_historiography, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('cca55951-e777-4545-9544-18f87defc05e', '').
narrative_ontology:cs_kernel_id(press_reformation_causality__strategic_deployment, press_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causality__strategic_deployment, reformist_theologians).
narrative_ontology:constraint_beneficiary(press_reformation_causality__strategic_deployment, printer_publishers).
narrative_ontology:constraint_beneficiary(press_reformation_causality__strategic_deployment, territorial_princes_magistrates).
narrative_ontology:constraint_victim(press_reformation_causality__strategic_deployment, roman_church_hierarchy).
narrative_ontology:constraint_victim(press_reformation_causality__strategic_deployment, lay_tithepaying_public).
narrative_ontology:constraint_victim(press_reformation_causality__strategic_deployment, radical_reformers).
narrative_ontology:constraint_victim(press_reformation_causality__strategic_deployment, print_shop_journeymen).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(press_reformation_causality__strategic_deployment, lay_tithepaying_public).
narrative_ontology:constraint_vindicates(press_reformation_causality__strategic_deployment, vernacular_scripture_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Luther, Melanchthon, and the Wittenberg circle write, translate, and license the texts the network prints; they set the doctrinal agenda and decide what counts as an authorized edition. They gain an interpretive authority formerly held by the Roman hierarchy, funded by princely salary and by benefices redirected from the old church. Exit is constrained: after excommunication they cannot return to a Roman career, and they depend on the printers and magistrates who shelter them.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, reformist_theologians, agenda_setter,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__strategic_deployment, reformist_theologians, beneficiary).

% Workshop owners in Wittenberg, Nuremberg, Basel, and Strasbourg invest in presses, paper, and labor, choose which manuscripts to print, and profit from a vernacular market that ecclesiastical licensing had kept thin. They push bestsellers and drop slow sellers, and some print across confessional lines when the market rewards it. Capital is sunk in equipment and livelihoods depend on continued controversy; a ban or a lost patron can ruin them.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, printer_publishers, beneficiary,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__strategic_deployment, printer_publishers, agenda_setter).

% Compositors, pressmen, and apprentices do the physical labor of typesetting and printing for wages set by the master. They bear the health costs of ink and lead, hold no share of the profits from bestselling pamphlets, and can be prosecuted for what they printed under a master's direction. Exit is bounded by the guild system, which ties them to a trade and a town.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, print_shop_journeymen, payer,
    powerless, immediate, trapped, regional).

% Electors, dukes, and city councils license printers, appoint preachers, issue church ordinances, and after the 1520s administer confiscated monasteries and tithes. They decide which confession a territory enforces and can shift allegiance when imperial politics makes it advantageous. They bear the cost of war with the Emperor but collect the revenues and jurisdictional power the Roman church loses.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, territorial_princes_magistrates, agenda_setter,
    institutional, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__strategic_deployment, territorial_princes_magistrates, beneficiary).

% Papacy, bishops, and religious orders lose tithes, benefices, monastic property, and the monopoly on scriptural interpretation in the territories that turn. They respond with bans, book burnings, indices, and prosecution, but enforcement depends on secular princes who increasingly prefer the reformers' terms. Their exit from the contest is constrained by doctrinal commitment and by the material stake in the revenues at issue.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, roman_church_hierarchy, payer,
    institutional, civilizational, constrained, global).

% Burghers, artisans, and peasants buy the pamphlets and catechisms, gain vernacular scripture and literacy, and also pay tithes to whichever confession prevails, fight in the wars that follow, and are least able to refuse the settlement of 1555. Their purchases gave the market its direction, but they do not sit where the church ordinances are written.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, lay_tithepaying_public, payer,
    powerless, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__strategic_deployment, lay_tithepaying_public, beneficiary).

% Karlstadt, MÃ¼ntzer, and the Anabaptist communities take the same scriptural principle further than the Wittenberg theologians: iconoclasm, communal goods, adult baptism. They printed briefly, then were suppressed, expelled, tortured, and executed by both Catholic and Protestant authorities. After 1525 they have no press access in the territories that ban them and no powerful protector.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, radical_reformers, payer,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__strategic_deployment, radical_reformers, excluded).

% Ecclesiastical and imperial officials examine books, seize and burn them, fine and imprison printers and sellers, and police fairs such as Frankfurt. They set the list of prohibited texts, but their authority depends on cooperation from the same magistrates who license the printers they would suppress, so enforcement is uneven and expensive.
narrative_ontology:constraint_stakeholder(press_reformation_causality__strategic_deployment, episcopal_and_imperial_censors, agenda_setter,
    institutional, generational, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causality__strategic_deployment, territorial_princes_magistrates).
narrative_ontology:fixing_cost_class(press_reformation_causality__strategic_deployment, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes and distributes reproducible vernacular texts through a commercial network, giving scattered reformist communities a shared vocabulary, hymnal, and catechism, pooling printers' capital and risk, and giving theologians a distribution channel that does not require episcopal permission.
% TRANSFER_FUNCTION: Moves money from book buyers to printers and authors; moves interpretive authority from the Roman hierarchy to reformist theologians and the magistrates who licensed them; and after the 1520s moves ecclesiastical property, tithes, and jurisdiction from the church to territorial princes and city councils.
% ABSENT_VOICES: Radical reformers who wanted the same scriptural principle turned against magisterial authority were printed briefly, then suppressed, expelled, or executed by the Protestant authorities the press had empowered; the illiterate rural majority, who paid tithes to whichever confession prevailed, left no print testimony; Catholic clergy in Protestant territories were dispossessed and had no press access there.
% DISAPPEARANCE_RATIONALE: Without the reformist print network, the Wittenberg movement would likely have remained a regional academic dispute: vernacular pamphlet circulation, shared hymnals and catechisms, and printers' investment are what let it scale past the university and survive imperial bans. The confessional map of 1555, the territorial church ordinances, and the transfer of ecclesiastical property would not have occurred in the same form.
% FOUNDING_PROBLEM: How to make a scriptural challenge to Rome's interpretive monopoly legible, reproducible, and fundable at scale without access to the church's revenue system or its pulpits.
% FOUNDING_PROBLEM_CORROBORATION: Catholic controversialists (Cochlaeus, Eck, Erasmus) attest the problem and dispute the resolution; radical reformers (MÃ¼ntzer, Karlstadt) attest it and dispute whether the reformers solved it or merely captured it; printer account books, imperial book-commission records, and the Edict of Worms attest the commercial and coercive dimensions from outside the beneficiary set.
narrative_ontology:disappearance_verdict(press_reformation_causality__strategic_deployment, world_rearranges).
narrative_ontology:founding_problem_status(press_reformation_causality__strategic_deployment, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causality__strategic_deployment, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causality__strategic_deployment, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causality__strategic_deployment, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causality__strategic_deployment_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(press_reformation_causality__strategic_deployment, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(press_reformation_causality__strategic_deployment_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.60 at interval end) is substantial because the alliance converted a genuinely useful coordination service into a transfer: book prices underwrote printer profits, the dissolution of monasteries moved property to princes, and both confessions levied tithes on the laity. Suppression (0.64) is high because persistence required licensing, bans, book burnings, and after the Peasants' War the coercive power of magisterial churches against radicals. Theater (0.38) is moderate: doctrinal justification was not merely decorative, but the share of polemic and ceremony relative to material bargaining rose as the movement institutionalized. Accessibility collapse (0.42) is moderate because alternatives (oral preaching, manuscript circulation, Catholic print, radical communalism) remained available, though unevenly. Resistance (0.52) reflects the sustained counter-press of the Roman hierarchy and the radical critique from within. All three temporal series share one time grid so no end-state value is substituted into earlier points.
 *
 * PERSPECTIVAL GAP:
 *   From the theologians' and princes' seats the arrangement is coordination with incidental gain; from the Roman hierarchy's seat it is expropriation; from the radical's seat it is a betrayal that turned a shared scriptural principle into a new coercive authority; from the journeyman's seat it is simply labor discipline. The engine computes these divergences from roles, power, and exit options; the narrative does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Theologians, printers, and princes sit toward the beneficiary end: they collect revenue, authority, or property and their exit is either real (princes can shift allegiance) or costly but possible. The Roman hierarchy, lay tithe-payers, radicals, and journeymen sit toward the target end: they bear transfers, war, persecution, or wage dependence with limited exit. Among the targets, radicals and journeymen are nearest the full-target end because their exit is trapped, while the lay public is somewhat damped because it received vernacular scripture and literacy in exchange for its tithes. The Roman hierarchy is a target despite its institutional power because the constraint was built to extract from precisely its monopoly.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to reform the church; by 1555 the arrangement had produced two administered churches and settled into territorial coercion. Whether the mandate is dead or still live is contested (founding_problem_status: contested), and the disappearance verdict is world_rearranges because the settlement depends on the arrangement. That combination does not trigger the capture/zombie flag, which requires dead mandate plus world_rearranges. Had the story shown a dead mandate (the scriptural question settled) with the same institutional persistence, the piton path would be the correct one. Conversely, had the metrics shown pure extraction with no coordination, the tangled-rope claim would fail and snare would be correct. The receipt surface is part of this: gain_flow names the princes, not the theologians, because the durable material gains of the contest landed in the magistrates' administration, while fixing_cost is prohibitive since the settlement had become the constitutional order of the Empire.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_instantiation,
    'Which reading of press_reformation_causality is best supported: strategic deployment, technological determinism, or co-constitution?',
    'Counterfactual comparison of regions with sympathetic magistrates versus regions where presses were banned, combined with printers'' correspondence and edition counts to see whether output tracked strategy or autonomous technological supply.',
    'A shift toward technological determinism would attribute the outcome to the press''s affordances and lower the extractiveness seated in the human alliance, reclassifying the arrangement toward rope; a shift toward co-constitution would distribute the constraint across technology and agents rather than seating it in this alliance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_instantiation, conceptual, 'Kernel-level ambiguity about where the causal weight sits.').

omega_variable(
    reading_disagreement_locus,
    'Do the three readings disagree about the locus of causation only, or also about the beneficiary set and the classification?',
    'For each reading, extract its claims about (a) causal locus, (b) who benefits, (c) whether the press is coordination or extraction; compare across the sibling constraint files.',
    'If the readings agree on (b) and (c) and differ only on (a), they are emphasis variants of one constraint with one epsilon and should be merged; if they differ on (b), they are distinct constraints and the family decomposition is correct as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'Whether the sibling readings are genuinely distinct constraints.').

omega_variable(
    lay_public_net_benefit,
    'Did the lay tithe-paying public net-benefit or net-pay from the reformist print apparatus?',
    'Household-level comparison of tithe and rent burdens before and after confessional change, combined with evidence on literacy and book ownership.',
    'If the public net-benefited, that seat''s directionality moves toward the beneficiary end and the extraction is concentrated on the Roman hierarchy; if it net-paid, the tangled-rope characterization strengthens and the beneficiaries are narrower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(lay_public_net_benefit, empirical, 'Whether the lay public was a beneficiary or a cost-bearer.').

omega_variable(
    suppression_attribution,
    'How much of the coercion is Roman-imperial and how much is Protestant-magisterial?',
    'Count prosecutions, expulsions, and executions of printers, sellers, and sectaries by authority of record from 1521 to 1555.',
    'If most suppression is by the new Protestant authorities, the arrangement is snare-like for radicals and the coordination claim weakens for them; if most is Roman-imperial, the coercion is largely the church''s counter-enforcement and the alliance''s coordination function survives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_attribution, empirical, 'Attributing coercive force between the two confessional authorities.').

omega_variable(
    printer_motive_mix,
    'Were printers driven by confessional commitment, commercial return, or both?',
    'Account-book analysis of profits across confessional lists, and cases of Catholic printing by Protestant shops and vice versa.',
    'If printers were mostly commercial, the beneficiary set is economic rather than confessional and the weaponization framing is more market than doctrine; if mostly confessional, the alliance is ideological and the extraction is a by-product.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(printer_motive_mix, empirical, 'Whether printer participation was confessional or commercial.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causality__strategic_deployment, 1517, 1555).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t1517, press_reformation_causality__strategic_deployment, theater_ratio, 1517, 0.12).
narrative_ontology:measurement(pres_tr_t1520, press_reformation_causality__strategic_deployment, theater_ratio, 1520, 0.15).
narrative_ontology:measurement(pres_tr_t1521, press_reformation_causality__strategic_deployment, theater_ratio, 1521, 0.2).
narrative_ontology:measurement(pres_tr_t1525, press_reformation_causality__strategic_deployment, theater_ratio, 1525, 0.26).
narrative_ontology:measurement(pres_tr_t1530, press_reformation_causality__strategic_deployment, theater_ratio, 1530, 0.3).
narrative_ontology:measurement(pres_tr_t1534, press_reformation_causality__strategic_deployment, theater_ratio, 1534, 0.33).
narrative_ontology:measurement(pres_tr_t1546, press_reformation_causality__strategic_deployment, theater_ratio, 1546, 0.36).
narrative_ontology:measurement(pres_tr_t1555, press_reformation_causality__strategic_deployment, theater_ratio, 1555, 0.38).

% Extraction over time
narrative_ontology:measurement(pres_be_t1517, press_reformation_causality__strategic_deployment, base_extractiveness, 1517, 0.3).
narrative_ontology:measurement(pres_be_t1520, press_reformation_causality__strategic_deployment, base_extractiveness, 1520, 0.36).
narrative_ontology:measurement(pres_be_t1521, press_reformation_causality__strategic_deployment, base_extractiveness, 1521, 0.44).
narrative_ontology:measurement(pres_be_t1525, press_reformation_causality__strategic_deployment, base_extractiveness, 1525, 0.52).
narrative_ontology:measurement(pres_be_t1530, press_reformation_causality__strategic_deployment, base_extractiveness, 1530, 0.54).
narrative_ontology:measurement(pres_be_t1534, press_reformation_causality__strategic_deployment, base_extractiveness, 1534, 0.58).
narrative_ontology:measurement(pres_be_t1546, press_reformation_causality__strategic_deployment, base_extractiveness, 1546, 0.62).
narrative_ontology:measurement(pres_be_t1555, press_reformation_causality__strategic_deployment, base_extractiveness, 1555, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t1517, press_reformation_causality__strategic_deployment, suppression_requirement, 1517, 0.25).
narrative_ontology:measurement(pres_su_t1520, press_reformation_causality__strategic_deployment, suppression_requirement, 1520, 0.32).
narrative_ontology:measurement(pres_su_t1521, press_reformation_causality__strategic_deployment, suppression_requirement, 1521, 0.48).
narrative_ontology:measurement(pres_su_t1525, press_reformation_causality__strategic_deployment, suppression_requirement, 1525, 0.6).
narrative_ontology:measurement(pres_su_t1530, press_reformation_causality__strategic_deployment, suppression_requirement, 1530, 0.55).
narrative_ontology:measurement(pres_su_t1534, press_reformation_causality__strategic_deployment, suppression_requirement, 1534, 0.62).
narrative_ontology:measurement(pres_su_t1546, press_reformation_causality__strategic_deployment, suppression_requirement, 1546, 0.7).
narrative_ontology:measurement(pres_su_t1555, press_reformation_causality__strategic_deployment, suppression_requirement, 1555, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causality__strategic_deployment, information_standard).
narrative_ontology:affects_constraint(press_reformation_causality__strategic_deployment, press_reformation_causality__technological_determinism).
narrative_ontology:affects_constraint(press_reformation_causality__strategic_deployment, press_reformation_causality__co_constitution).

% DUAL FORMULATION NOTE:
% The Reformation print question decomposes into three readings of one kernel: technological determinism (the press as autonomous cause), strategic deployment (this story: agents weaponizing the press), and co-constitution (feedback between print economy and religious controversy). They share the same referent but author different epsilon: the determinist reading attributes extraction to the technology's affordances (low agent extraction), this reading seats it in the alliance (substantial extraction), and the co-constitution reading distributes it across both (intermediate).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
