% ============================================================================
% CONSTRAINT STORY: ai_governance_legitimacy__magisterial_subsidiarity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_governance_legitimacy__magisterial_subsidiarity_reading, []).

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
 *   constraint_id: ai_governance_legitimacy__magisterial_subsidiarity_reading
 *   human_readable: Magisterial Subsidiarity Reading of AI Governance Legitimacy
 *   domain: theological_ethics/technology_governance/political_theology
 *
 * SUMMARY:
 *   AI governance legitimacy, on this reading, is conferred by conformity to
 *   Catholic Social Doctrine -- the common good, subsidiarity, solidarity,
 *   and the universal destination of goods -- as authoritatively interpreted
 *   by the Magisterium, and technology is legitimate only insofar as it is
 *   subordinated to those principles through transparent accountability,
 *   participatory governance, and protection of the vulnerable. The
 *   arrangement is a hybrid: it genuinely coordinates (it gives a global
 *   institution, states, firms, and international bodies a shared criterion
 *   none of them could derive alone, and it names harms that purely technical
 *   governance misses), and it also extracts (interpretive authority
 *   concentrates in a body no woman can join, the faithful bear the cost of
 *   conscience formation and doctrinal discipline, and the institution's
 *   moral authority is reproduced by the same structure that disciplines
 *   them). This story is one reading of the ai_governance_legitimacy kernel;
 *   the sibling comparison and the cross-reading epsilon rationale are
 *   recorded in commentary.kernel_context. The claim (tangled_rope) and the
 *   metrics (extractiveness 0.50, suppression 0.40, theater 0.32) are
 *   authored independently: the claim states what the structure is, the
 *   metrics state what it does, and where they diverge the engine's
 *   computation is the measurement.
 *
 * KEY AGENTS:
 *   - magisterium: agenda setter and primary collector (institutional/constrained) -- administers the interpretive authority and accrues the legitimacy it generates
 *   - workers, families: beneficiaries (moderate/constrained) -- protected by the framework's demands on developers, not seated in its interpretation
 *   - global_south_communities, marginalized_populations: beneficiaries (powerless/trapped) -- named as the objects of protection; bear the AI harms the framework addresses but have no voice in the interpretation
 *   - private_tech_monopolies, extractive_finance: payers (powerful/arbitrage and mobile) -- bear moral-suasion and regulatory pressure; can arbitrage jurisdictions
 *   - military_industrial_complex: payer (institutional/constrained) -- bears the pressure directly and cannot relocate
 *   - faithful_under_moral_teaching: payer (powerless/identity locked) -- subjected to the teaching authority; exit costs family, community, and meaning
 *   - lay_theologians_and_dissenters: payer (moderate/constrained) -- bear doctrinal review and employment consequences
 *   - catholic_civil_society_networks: enforcement arm (organized/constrained) -- translate teaching into policy pressure
 *   - international_policy_bodies: observer (institutional/analytical) -- receive the advocacy and decide whether to elevate its vocabulary
 *   - other_traditions_and_secular_ethicists: excluded (moderate/mobile) -- would contest the interpretive claim but are outside the seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_governance_legitimacy__magisterial_subsidiarity_reading, 0.5).
domain_priors:suppression_score(ai_governance_legitimacy__magisterial_subsidiarity_reading, 0.4).
domain_priors:theater_ratio(ai_governance_legitimacy__magisterial_subsidiarity_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__magisterial_subsidiarity_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__magisterial_subsidiarity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_governance_legitimacy__magisterial_subsidiarity_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_governance_legitimacy__magisterial_subsidiarity_reading, tangled_rope).
narrative_ontology:human_readable(ai_governance_legitimacy__magisterial_subsidiarity_reading, "Magisterial Subsidiarity Reading of AI Governance Legitimacy").
narrative_ontology:topic_domain(ai_governance_legitimacy__magisterial_subsidiarity_reading, "theological_ethics/technology_governance/political_theology").

domain_priors:requires_active_enforcement(ai_governance_legitimacy__magisterial_subsidiarity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_governance_legitimacy__magisterial_subsidiarity_reading, '41874adb-cc41-4a5d-be1f-2910f80292b0').
narrative_ontology:cs_kernel_codification('41874adb-cc41-4a5d-be1f-2910f80292b0', fixed_text).
narrative_ontology:cs_authority_grounding('41874adb-cc41-4a5d-be1f-2910f80292b0', lineage).
narrative_ontology:cs_interpretation_layer_present('41874adb-cc41-4a5d-be1f-2910f80292b0').
narrative_ontology:cs_reading_relation('41874adb-cc41-4a5d-be1f-2910f80292b0', ai_governance_legitimacy__technocratic_optimization_reading, forecloses).
narrative_ontology:cs_reading_relation('41874adb-cc41-4a5d-be1f-2910f80292b0', ai_governance_legitimacy__democratic_pluralist_reading, influences).
narrative_ontology:cs_reading_relation('41874adb-cc41-4a5d-be1f-2910f80292b0', ai_governance_legitimacy__market_libertarian_reading, coexists_with).
narrative_ontology:cs_axiom('41874adb-cc41-4a5d-be1f-2910f80292b0', foundational, human_dignity_priority_over_technical_efficiency).
narrative_ontology:cs_axiom_status(human_dignity_priority_over_technical_efficiency, holdable).
narrative_ontology:cs_axiom_grounding('41874adb-cc41-4a5d-be1f-2910f80292b0', human_dignity_priority_over_technical_efficiency, deontological).
narrative_ontology:cs_axiom('41874adb-cc41-4a5d-be1f-2910f80292b0', foundational, magisterial_interpretation_of_common_good_authoritative).
narrative_ontology:cs_axiom_status(magisterial_interpretation_of_common_good_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('41874adb-cc41-4a5d-be1f-2910f80292b0', magisterial_interpretation_of_common_good_authoritative, theological).
narrative_ontology:cs_axiom('41874adb-cc41-4a5d-be1f-2910f80292b0', secondary, subsidiarity_as_negative_limit_only).
narrative_ontology:cs_axiom_status(subsidiarity_as_negative_limit_only, overridden).
narrative_ontology:cs_axiom_grounding('41874adb-cc41-4a5d-be1f-2910f80292b0', subsidiarity_as_negative_limit_only, conventional).
narrative_ontology:cs_reference_frame('41874adb-cc41-4a5d-be1f-2910f80292b0', magisterial_moral_oversight_of_technics).
narrative_ontology:cs_drift_state('41874adb-cc41-4a5d-be1f-2910f80292b0', ai_governance_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('41874adb-cc41-4a5d-be1f-2910f80292b0', '').
narrative_ontology:cs_kernel_id(ai_governance_legitimacy__magisterial_subsidiarity_reading, ai_governance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, magisterium).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, workers).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, families).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, global_south_communities).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, marginalized_populations).
narrative_ontology:constraint_victim(ai_governance_legitimacy__magisterial_subsidiarity_reading, private_tech_monopolies).
narrative_ontology:constraint_victim(ai_governance_legitimacy__magisterial_subsidiarity_reading, military_industrial_complex).
narrative_ontology:constraint_victim(ai_governance_legitimacy__magisterial_subsidiarity_reading, extractive_finance).
narrative_ontology:constraint_victim(ai_governance_legitimacy__magisterial_subsidiarity_reading, faithful_under_moral_teaching).
narrative_ontology:constraint_victim(ai_governance_legitimacy__magisterial_subsidiarity_reading, lay_theologians_and_dissenters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__magisterial_subsidiarity_reading, faithful_under_moral_teaching).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__magisterial_subsidiarity_reading, common_good).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__magisterial_subsidiarity_reading, subsidiarity).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__magisterial_subsidiarity_reading, solidarity).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__magisterial_subsidiarity_reading, universal_destination_of_goods).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets Catholic Social Doctrine for application to AI governance through encyclicals, declarations, and doctrinal notes. Its teaching binds Catholic institutions and is offered to states and international bodies as moral authority. It cannot set aside its teaching office without ceasing to be what it is, and it is bound by its own prior formulations and the received tradition, which limits how fast it can revise. It collects the interpretive authority the arrangement generates.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, magisterium, agenda_setter,
    institutional, civilizational, constrained, global).

% Caritas agencies, Catholic NGOs, universities, and advocacy offices translate the teaching into policy submissions, humanitarian work, and coalitions with other religious and secular groups. Their resources depend on ecclesial approval and donor support, so they cannot advocate positions that break with the teaching, but they carry the day-to-day enforcement through moral suasion, shareholder pressure, and civil-society mobilization.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, catholic_civil_society_networks, agenda_setter,
    organized, generational, constrained, global).

% Their bargaining position, workplace safety, and social protection are the named objects of the doctrine's demands on employers and on AI deployment. They receive the protection only insofar as the framework's moral pressure reaches actual firms; they do not participate in the interpretation that defines what protection they get, and their alternative is to organize outside the framework.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, workers, beneficiary,
    moderate, biographical, constrained, global).

% Named as the primary social unit that subsidiarity protects from absorption by larger bodies. They receive the doctrine's protection against data extraction, attention capture, and the surveillance of children, but they hold no interpretive office, and their local circumstances vary widely from what a universal teaching addresses.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, families, beneficiary,
    moderate, generational, constrained, local).

% Bear the labor conditions, mineral extraction, and data colonialism that AI supply chains produce. The doctrine names them as primary addressees of the universal destination of goods, but they have no seat in the interpretive process and no capacity to refuse either the AI systems or the framework that speaks for them; their protection depends on pressure exerted by others.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, global_south_communities, beneficiary,
    powerless, generational, trapped, global).

% People with disabilities, migrants, the poor, and the elderly subject to automated decisions. The doctrine's option for the poor addresses them, but the same teaching authority also constrains their access to reproductive and gender-affirming care, so they receive protection on one dimension while bearing restriction on another.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, marginalized_populations, beneficiary,
    powerless, biographical, trapped, global).

% Subjected to moral suasion, shareholder pressure, and the prospect of regulation justified in dignity terms. They can relocate development, select jurisdictions with lighter moral expectations, and adopt the framework's language selectively as reputational cover; the cost they bear is reputational and political rather than existential.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, private_tech_monopolies, payer,
    powerful, generational, arbitrage, global).

% Named by the doctrine as the target of the universal destination of goods and as the beneficiary of debt structures repeatedly condemned. It bears moral and political pressure, but it can move capital across jurisdictions faster than any moral authority can follow.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, extractive_finance, payer,
    powerful, generational, mobile, global).

% Autonomous weapons and surveillance procurement are the object of the Church's most explicit condemnations. It bears the moral pressure directly, but its funding depends on state budgets and its mission on sovereign mandate, so it cannot easily relocate or rebrand; the cost it bears from the arrangement is higher than the tech sector's.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, military_industrial_complex, payer,
    institutional, generational, constrained, national).

% Catholics whose moral reasoning is formed by the teaching, including those it protects and those whose lives it constrains: conscience formation, sacramental access, marriage rules, and the moral authority that structures self-understanding. Leaving means losing community, family, and a framework of meaning, so the cost of refusing the interpretation cannot be priced in ordinary terms.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, faithful_under_moral_teaching, payer,
    powerless, biographical, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(ai_governance_legitimacy__magisterial_subsidiarity_reading, faithful_under_moral_teaching, beneficiary).

% Theologians, lay ministers, and Catholic academics who face doctrinal review, licensing requirements, and employment consequences when their work diverges. Their livelihoods and standing are tied to institutions they do not control, and the sanctions they face are procedural rather than violent.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, lay_theologians_and_dissenters, payer,
    moderate, biographical, constrained, global).

% UN agencies, the European Union, and the Holy See's diplomatic interlocutors receive the advocacy and translate it into declarations. They treat the teaching as testimony among others, weigh it against other religious and secular inputs, and can elevate its vocabulary into binding texts or leave it aspirational.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, international_policy_bodies, observer,
    institutional, generational, analytical, global).

% Would contest the claim that the Magisterium is the authoritative interpreter of the common good for AI governance. They are present in the policy conversation but not in the interpretive seat, and their mobility is real: they can pursue other coalitions and vocabularies, which is why their exclusion costs them far less than it costs the faithful.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__magisterial_subsidiarity_reading, other_traditions_and_secular_ethicists, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_governance_legitimacy__magisterial_subsidiarity_reading, magisterium).
narrative_ontology:fixing_cost_class(ai_governance_legitimacy__magisterial_subsidiarity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, transmissible criterion for evaluating technological systems against human dignity, letting Catholic institutions, states, and firms coordinate on what counts as a morally acceptable deployment without each party deriving the criterion from scratch, and coordinating the internal life of a global institution around a common standard.
% TRANSFER_FUNCTION: Moves moral authority and interpretive legitimacy toward the Magisterium and the ecclesial institutions carrying its teaching, and applies moral pressure outward onto AI developers, defense procurement, and finance. Material resources flow the other way: donations, institutional assets, and charitable capacity from the faithful and from public partnerships into the networks that carry the teaching.
% ABSENT_VOICES: Women, who cannot hold the magisterial office but are a majority of the Church's workforce and primary subjects of some of its moral teaching; lay Catholics who dissent on sexual and gender doctrine; non-Catholic religious traditions and secular ethicists, who are the excluded seat; and the Global South communities named as beneficiaries but never seated in the interpretation. They would contest the premise that the common good is authoritatively interpreted by a body none of them can join.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the doctrinal pressure on AI firms, the moral vocabulary Catholic networks feed into international declarations, and the internal authority structure that disciplines lay theologians would all lose their source at once. Firms would lose a constraint but also a reputational opportunity; the faithful under teaching would gain individual freedom of conscience but lose a shared framework and, for many, community; Global South communities would lose an advocate without gaining a seat. The other readings of the kernel would expand into the vacated space. Governance would not collapse, but the normative landscape would reorganize around whichever reading filled it.
% FOUNDING_PROBLEM: Industrial-era dislocation: mass labor exploitation, concentrated economic power, the totalizing state, and the atomization of community under liberal capitalism. The Church needed a framework that neither sanctified market atomization nor accepted collectivist absorption of the person, and that could address technological and economic change without surrendering moral evaluation of it to experts or markets.
% FOUNDING_PROBLEM_CORROBORATION: The Magisterium attests that the founding problem remains live, most recently in the technocratic-paradigm critique of Laudato si' and in Antiqua et Nova. External corroboration exists for the problem's persistence (labor historians and political economists independently document concentration in AI supply chains), but no party outside the Church's own network attests that the magisterial framework is the appropriate answer. Catholic theologians outside the Magisterium and secular ethicists contest whether a doctrinal apparatus developed for industrial capital addresses the AI governance problem or a neighboring one.
narrative_ontology:disappearance_verdict(ai_governance_legitimacy__magisterial_subsidiarity_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_governance_legitimacy__magisterial_subsidiarity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_governance_legitimacy__magisterial_subsidiarity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_governance_legitimacy__magisterial_subsidiarity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_governance_legitimacy__magisterial_subsidiarity_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_governance_legitimacy__magisterial_subsidiarity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_governance_legitimacy__magisterial_subsidiarity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_governance_legitimacy__magisterial_subsidiarity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.50) is substantial but not extreme: the arrangement's authority is real and its protective function is real, yet the authority is concentrated and its benefits flow to the institution as well as to the protected. Suppression (0.40) is moderate: coercion is procedural and sacramental rather than violent, and it has declined across the interval as the Church lost temporal power; for the identity-locked seat it is high in practice because the cost of refusal is a whole framework of meaning. Theater (0.32) is rising: doctrinal production on AI has outpaced any binding effect, which is Goodhart drift toward statement output, but the advocacy function remains real, so the arrangement is not inert. Accessibility collapse (0.45) is middling: alternatives are abundant outside the Church and costly to reach inside it. Resistance (0.48) comes from the tech sector, from secular and pluralist critics, and from lay dissent. All twenty-four measurements sit on one shared eight-point grid (1891, 1931, 1961, 1991, 2004, 2015, 2020, 2025) so no metric is sampled where another is not; the interval runs from Rerum Novarum to the AI-era statements. The trajectory shows extraction rising as the Church's reach globalized while its coercive capacity fell, and theater rising steadily.
 *
 * PERSPECTIVAL GAP:
 *   From the Magisterium's seat the arrangement is the transmission of moral truth: principles true of human flourishing, applied with care, offered to a world that ignores them. From the faithful-under-teaching seat it is a structure that forms the self and prices exit at the level of family and meaning. From the tech monopoly's seat it is an external moral constraint that can be arbitraged across jurisdictions and quoted selectively. From the Global South seat it is a promise of protection issued by a body in which they have no voice. From the excluded pluralist seat it is one voice among many claiming to be more than one. The engine computes these seat classifications from the declared roles, power atoms, and exit options; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the Magisterium (which collects the interpretive authority the arrangement generates) together with workers, families, Global South communities, and marginalized populations (who receive the protective intent; the powerless seats are trapped with respect to the AI systems and the framework alike, which is why their protection depends entirely on others' pressure). Targets are the tech monopolies and extractive finance (powerful, arbitrage or mobile: they bear moral pressure but can relocate, so their directionality is damped toward the middle), the military-industrial complex (institutional, constrained: less able to relocate), the faithful under moral teaching (powerless, identity-locked: nearer the full-target end than any other seat because exit costs identity), and lay theologians and dissenters (moderate, constrained). No directionality overrides are authored: the asymmetry is already carried by the beneficiary and victim declarations plus exit options, and an override keyed to a power atom would misapply to the other agents sharing that atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with extraction (tangled rope), pure extraction with a coordination story (snare), or an atrophied institution performing its old function (piton). A snare reading would predict no genuine coordination benefit and victims with no protective return; but workers, families, and the marginalized do receive a real normative advocate that technical governance does not supply, and the tech sector's active resistance is evidence that the constraint bites. A piton reading would predict that no one profits and no one is hurt enough to act; but the Magisterium profits in authority and the disciplined firms lobby against it, so the cost asymmetry is not the piton's. What remains is the hybrid: genuine coordination and asymmetric extraction through one structure. The theater ratio is rising (0.10 to 0.32), which is the drift signal to watch: if the AI-era statements never bind anything, the coordination component atrophies while the authority component persists.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of ai_governance_legitimacy located structurally?',
    'Compare per-seat classifications across the four sibling readings: if the divergence concentrates in the authority-source seat (magisterium vs. assembly vs. market vs. expert body) rather than in the beneficiary set, the kernel''s contest is over authority grounding, not over who is protected.',
    'If the divergence is authority-only, this reading and the democratic pluralist reading may coexist in one polity (Church as moral interlocutor, state as decision procedure); if the beneficiary sets diverge as well, they are structurally distinct constraints rather than framings of one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of the ai_governance_legitimacy kernel; the contest is over authority grounding.').

omega_variable(
    natural_law_or_institutional_authority,
    'Is this reading''s force a matter of moral truth (the principles are structurally true of human flourishing) or of institutional authority (the interpretive monopoly extracts from the faithful)?',
    'Compare the reading''s operational profile in settings where the Church holds no political leverage: if the principles still constrain AI discourse by argumentative force, the moral-truth component is real; if the effect tracks institutional leverage only, it is authority extraction.',
    'If moral truth dominates, extractiveness is overstated and the protection of beneficiaries is genuine; if institutional authority dominates, the internal payers carry the extraction and the tangled_rope should be read as a snare with coordination cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_law_or_institutional_authority, conceptual, 'Whether the magisterial claim rests on moral truth or on institutional authority.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the suppression experienced by the faithful under moral teaching structural (canonical penalties, employment, sacramental access) or internalized (conscience formation, identity fusion)?',
    'Post-exit suppression trajectory: measure the persistence of moral anxiety and community loss among those who leave or dissent after formal penalties are removed.',
    'If internalized, the effective suppression is higher than the structural measure suggests, the identity-locked exit dominates, and that seat''s directionality moves toward the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism for the faithful under moral teaching.').

omega_variable(
    magisterial_claim_vs_principles_framing,
    'Is the constraint the Magisterium''s authority claim, or Catholic Social Doctrine itself as applied to AI?',
    'Author two stories: one assessing extraction against the interpretive authority (who decides), one assessing it against the principles'' substantive demands on AI developers (what is required). Compare the resulting classifications.',
    'The authority framing concentrates extraction in the interpretive seats; the principles framing distributes it to tech corporations and states. The two produce different commitment-system readings: lineage authority with an interpretation layer versus a distributed normative standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(magisterial_claim_vs_principles_framing, conceptual, 'Framing under-determination: authority claim versus substantive principles.').

omega_variable(
    doctrinal_development_or_category_retrofit,
    'Is the AI-era application of Catholic Social Doctrine a genuine development of the tradition or a retrofit of industrial-era categories onto a structurally different technology?',
    'Compare the specific normative demands the doctrine generates for AI (data dignity, algorithmic opacity, concentration of compute) against those it generated for industrial capital: if the categories require substantial revision, the retrofit hypothesis gains support.',
    'If retrofit, the theater ratio is understated and the arrangement drifts toward an atrophied teaching whose analytic grip on the technology''s specific harms weakens while its institutional authority persists.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(doctrinal_development_or_category_retrofit, conceptual, 'Whether AI-era social doctrine is development or category retrofit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_governance_legitimacy__magisterial_subsidiarity_reading, 1891, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_gov_magisterial_tr_t1891, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 1891, 0.1).
narrative_ontology:measurement(ai_gov_magisterial_tr_t1931, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 1931, 0.14).
narrative_ontology:measurement(ai_gov_magisterial_tr_t1961, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 1961, 0.18).
narrative_ontology:measurement(ai_gov_magisterial_tr_t1991, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 1991, 0.22).
narrative_ontology:measurement(ai_gov_magisterial_tr_t2004, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 2004, 0.25).
narrative_ontology:measurement(ai_gov_magisterial_tr_t2015, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 2015, 0.28).
narrative_ontology:measurement(ai_gov_magisterial_tr_t2020, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 2020, 0.3).
narrative_ontology:measurement(ai_gov_magisterial_tr_t2025, ai_governance_legitimacy__magisterial_subsidiarity_reading, theater_ratio, 2025, 0.32).

% Extraction over time
narrative_ontology:measurement(ai_gov_magisterial_be_t1891, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 1891, 0.38).
narrative_ontology:measurement(ai_gov_magisterial_be_t1931, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 1931, 0.44).
narrative_ontology:measurement(ai_gov_magisterial_be_t1961, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 1961, 0.49).
narrative_ontology:measurement(ai_gov_magisterial_be_t1991, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 1991, 0.52).
narrative_ontology:measurement(ai_gov_magisterial_be_t2004, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 2004, 0.53).
narrative_ontology:measurement(ai_gov_magisterial_be_t2015, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 2015, 0.51).
narrative_ontology:measurement(ai_gov_magisterial_be_t2020, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 2020, 0.5).
narrative_ontology:measurement(ai_gov_magisterial_be_t2025, ai_governance_legitimacy__magisterial_subsidiarity_reading, base_extractiveness, 2025, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(ai_gov_magisterial_su_t1891, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 1891, 0.75).
narrative_ontology:measurement(ai_gov_magisterial_su_t1931, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 1931, 0.64).
narrative_ontology:measurement(ai_gov_magisterial_su_t1961, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 1961, 0.54).
narrative_ontology:measurement(ai_gov_magisterial_su_t1991, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 1991, 0.46).
narrative_ontology:measurement(ai_gov_magisterial_su_t2004, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 2004, 0.42).
narrative_ontology:measurement(ai_gov_magisterial_su_t2015, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 2015, 0.4).
narrative_ontology:measurement(ai_gov_magisterial_su_t2020, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 2020, 0.39).
narrative_ontology:measurement(ai_gov_magisterial_su_t2025, ai_governance_legitimacy__magisterial_subsidiarity_reading, suppression_requirement, 2025, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_governance_legitimacy__magisterial_subsidiarity_reading, identity_coordination).
narrative_ontology:affects_constraint(ai_governance_legitimacy__magisterial_subsidiarity_reading, ai_governance_legitimacy__democratic_pluralist_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__magisterial_subsidiarity_reading, ai_governance_legitimacy__market_libertarian_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__magisterial_subsidiarity_reading, ai_governance_legitimacy__technocratic_optimization_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition: the label ai_governance_legitimacy covers four structurally distinct claims about the source of legitimacy. Per the epsilon-invariance principle they are separate constraints, each with its own referent arrangement, beneficiary set, and authority grounding, linked here so that degradation in one propagates to the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
