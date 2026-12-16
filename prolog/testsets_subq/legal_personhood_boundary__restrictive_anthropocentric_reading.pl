% ============================================================================
% CONSTRAINT STORY: legal_personhood_boundary__restrictive_anthropocentric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legal_personhood_boundary__restrictive_anthropocentric_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: legal_personhood_boundary__restrictive_anthropocentric_reading
 *   human_readable: Born-Human Personhood Boundary (Restrictive Anthropocentric Reading)
 *   domain: legal/constitutional/rights-theory
 *
 * SUMMARY:
 *   The personhood boundary is the legal settlement that decides, before any
 *   dispute reaches its merits, who can hold rights, consent, be bound, own,
 *   and appear. This story is the restrictive anthropocentric reading of that
 *   kernel: legal personality attaches to born humans, with cognitive
 *   capacity administered afterward. Under this reading fetuses, ecosystems,
 *   and AI fall outside the rights-bearing set, pregnant persons hold sole
 *   authority over gestation, and environmental protection is routed through
 *   human interests. The reading is claimed as a coordination solution and
 *   described with hybrid metrics: it does resolve a real determinacy
 *   problem, and it also allocates costs to the entities it excludes and to
 *   born humans whose capacity is questioned. The claim/metric gap is
 *   deliberate; the engine measures it.
 *
 * KEY AGENTS:
 *   - pregnant_persons: primary beneficiary of the autonomy allocation (moderate/constrained) - shielded from state interference during gestation, still exposed to capacity and fetal-harm proceedings
 *   - cognitively_disabled_persons: payer (powerless/constrained) - personhood admitted, agency routed through guardians
 *   - nonhuman_animals: payer (powerless/trapped) - no standing, property status
 *   - fetuses_and_embryos: excluded claimant (powerless/trapped) - represented only by revocable proxies
 *   - rivers_and_watersheds: excluded non-agent (powerless/trapped) - interests routed through human claimants
 *   - ai_systems: excluded claimant (powerless/trapped) - instruments of their deployers
 *   - reproductive_healthcare_providers: beneficiary (organized/constrained) - legal room to treat, administer the capacity clause
 *   - incorporated_enterprises: beneficiary (organized/mobile) - legal persons who satisfy none of the stated criteria
 *   - constitutional_courts: agenda-setter (institutional/constrained) - draw and enforce the line
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legal_personhood_boundary__restrictive_anthropocentric_reading, 0.55).
domain_priors:suppression_score(legal_personhood_boundary__restrictive_anthropocentric_reading, 0.68).
domain_priors:theater_ratio(legal_personhood_boundary__restrictive_anthropocentric_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__restrictive_anthropocentric_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__restrictive_anthropocentric_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(legal_personhood_boundary__restrictive_anthropocentric_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legal_personhood_boundary__restrictive_anthropocentric_reading, tangled_rope).
narrative_ontology:human_readable(legal_personhood_boundary__restrictive_anthropocentric_reading, "Born-Human Personhood Boundary (Restrictive Anthropocentric Reading)").
narrative_ontology:topic_domain(legal_personhood_boundary__restrictive_anthropocentric_reading, "legal/constitutional/rights-theory").

domain_priors:requires_active_enforcement(legal_personhood_boundary__restrictive_anthropocentric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legal_personhood_boundary__restrictive_anthropocentric_reading, 'abcb23a7-8aaf-43db-8c64-c9acdfb84e16').
narrative_ontology:cs_kernel_codification('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', formalized).
narrative_ontology:cs_authority_grounding('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', lineage).
narrative_ontology:cs_interpretation_layer_present('abcb23a7-8aaf-43db-8c64-c9acdfb84e16').
narrative_ontology:cs_reading_relation('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', legal_personhood_boundary__developmental_potentiality_reading, forecloses).
narrative_ontology:cs_reading_relation('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', legal_personhood_boundary__functional_capacity_reading, coexists_with).
narrative_ontology:cs_axiom('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', foundational, born_human_is_the_personhood_unit).
narrative_ontology:cs_axiom_status(born_human_is_the_personhood_unit, holdable).
narrative_ontology:cs_axiom_grounding('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', born_human_is_the_personhood_unit, conventional).
narrative_ontology:cs_axiom('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', secondary, bodily_integrity_outranks_prenatal_claim).
narrative_ontology:cs_axiom_status(bodily_integrity_outranks_prenatal_claim, holdable).
narrative_ontology:cs_axiom_grounding('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', bodily_integrity_outranks_prenatal_claim, deontological).
narrative_ontology:cs_reference_frame('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', born_alive_common_law_settlement).
narrative_ontology:cs_drift_state('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', contemporary_claimant_proliferation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('abcb23a7-8aaf-43db-8c64-c9acdfb84e16', '').
narrative_ontology:cs_kernel_id(legal_personhood_boundary__restrictive_anthropocentric_reading, legal_personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__restrictive_anthropocentric_reading, pregnant_persons).
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__restrictive_anthropocentric_reading, reproductive_healthcare_providers).
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__restrictive_anthropocentric_reading, incorporated_enterprises).
narrative_ontology:constraint_victim(legal_personhood_boundary__restrictive_anthropocentric_reading, cognitively_disabled_persons).
narrative_ontology:constraint_victim(legal_personhood_boundary__restrictive_anthropocentric_reading, nonhuman_animals).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(legal_personhood_boundary__restrictive_anthropocentric_reading, pregnant_persons).
narrative_ontology:constraint_vindicates(legal_personhood_boundary__restrictive_anthropocentric_reading, born_alive_rule).
narrative_ontology:constraint_vindicates(legal_personhood_boundary__restrictive_anthropocentric_reading, reproductive_autonomy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Under this reading she is the only rights-holder during gestation: consent to or refusal of treatment, continuation or termination, all rest with her, and the state's interest in the prenatal entity does not outweigh her personhood. She also carries the boundary's residual costs - capacity questions, fetal-harm prosecutions in jurisdictions that layer prenatal interests on top of the line, and the burden of proving she falls inside it. Exit is constrained: she can move jurisdictions only if she has the resources to move.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, pregnant_persons, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legal_personhood_boundary__restrictive_anthropocentric_reading, pregnant_persons, payer).

% They gain legal room from the boundary: termination, contraception, and end-of-life care can be provided without fetal-personhood liability, and the capacity clause is what they administer at the bedside. Their exposure tracks the boundary's location exactly, which is why they appear as litigants in nearly every case that moves it. They are constrained by licensing and by the jurisdiction in which they practice.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, reproductive_healthcare_providers, beneficiary,
    organized, biographical, constrained, national).

% Legal persons by fiction who satisfy none of the boundary's stated criteria: not born, not human, not capacitated in the sense the reading names. They gain from the boundary's stability in property and contract and from the continued exclusion of non-human claimants who might otherwise appear against them. Their standing is the anomaly that shows the born-human criterion is not applied uniformly.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, incorporated_enterprises, beneficiary,
    organized, generational, mobile, global).

% They draw and redraw the line in standing, abortion, guardianship, and animal-welfare cases, and their institutional authority depends on the line appearing determinate rather than arbitrary. They are bound by constitutional text and by their own precedent, and they can shift the boundary only by overruling themselves or by being overruled.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Born humans whose capacity is questioned: guardianship, competency proceedings, and substituted judgment decide whether they can consent, marry, vote, or litigate in their own name. The boundary admits them as persons but routes their agency through others; the capacity clause is where they pay, and exit from that route requires proving capacity on someone else's terms.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, cognitively_disabled_persons, payer,
    powerless, biographical, constrained, national).

% Sentient but outside the boundary. They can be harmed in ways the law recognizes, if at all, only through human intermediaries, and in most jurisdictions they remain property. They bear the boundary's costs with no possibility of appearing to contest it, and their exclusion is enforced by the same standing doctrines that protect the human line.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, nonhuman_animals, payer,
    powerless, biographical, trapped, global).

% Cannot appear, consent, or be harmed in the eyes of this reading before birth. Their claimed interests are voiced only by third-party proxies whose standing is derivative and revocable, and the boundary's point is precisely to leave those claims without a rights-holder. Exit is unavailable to them by construction.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, fetuses_and_embryos, excluded,
    powerless, immediate, trapped, national).

% An ecological system with no voice and, under this reading, no interest the law can weigh directly: protection must be routed through the interests of downstream humans. Rights-of-nature experiments in other jurisdictions are the live alternative this reading forecloses domestically. It is not an agent; it is listed because the boundary's cost falls on it.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, rivers_and_watersheds, excluded,
    powerless, generational, trapped, regional).
narrative_ontology:stakeholder_non_agent(legal_personhood_boundary__restrictive_anthropocentric_reading, rivers_and_watersheds).

% Non-human cognitive agents: under this reading, however their capacities are described, they cannot be rights-holders; they remain instruments of the humans who deploy them. They are the newest claimant class pressing on the capacity clause, the only part of the criterion that could ever be stretched toward them.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__restrictive_anthropocentric_reading, ai_systems, excluded,
    powerless, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legal_personhood_boundary__restrictive_anthropocentric_reading, diffuse).
narrative_ontology:fixing_cost_class(legal_personhood_boundary__restrictive_anthropocentric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles, before any dispute reaches its merits, who can hold a right, give a valid consent, be bound by a duty, own property, or appear in court. A legal system that cannot answer this cannot adjudicate anything; the boundary supplies one determinate answer - birth into the human species - and administers capacity questions afterward.
% TRANSFER_FUNCTION: Moves legal voice: standing, consent, and liability are concentrated in born human persons and in the institutions that act in their name, while entities outside the boundary have their interests carried, if at all, by derivative human proxies. In its reproductive application it moves decisional authority over gestation from the state to the pregnant person.
% ABSENT_VOICES: Fetuses, animals, rivers, and AI systems cannot appear; they are spoken for, if at all, by human proxies whose standing is revocable. Cognitively disabled persons appear through guardians. Nothing in the boundary's operation requires the excluded to be heard, so the boundary's apparent consensus is not evidence that the excluded consent.
% DISAPPEARANCE_RATIONALE: Standing doctrine, abortion law, guardianship, property, criminal liability, and medical consent all presuppose an answer to who is a person. Without the boundary each would have to be re-specified, and every excluded claimant class would have to be admitted or excluded by some other criterion; the world would not stay the same.
% FOUNDING_PROBLEM: Legal systems needed a determinate, administrable answer to who holds rights and can be bound by duties, so that courts could act without first adjudicating the moral worth of every claimant; the birth line also had the effect, in this reading's account, of keeping the state out of gestation.
% FOUNDING_PROBLEM_CORROBORATION: Courts, legislators, and medical regulators across jurisdictions attest that the determinacy problem is live and that some line is unavoidable. Critics from disability rights, animal law, environmental law, and AI governance attest that the boundary answers it by fiat, and that corporate personality plus the near-universal presumption of capacity for born humans show the operative criterion is neither birth nor capacity. No corroboration comes from the excluded classes themselves; they cannot appear, which is itself part of the finding.
narrative_ontology:disappearance_verdict(legal_personhood_boundary__restrictive_anthropocentric_reading, world_rearranges).
narrative_ontology:founding_problem_status(legal_personhood_boundary__restrictive_anthropocentric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legal_personhood_boundary__restrictive_anthropocentric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legal_personhood_boundary__restrictive_anthropocentric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legal_personhood_boundary__restrictive_anthropocentric_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legal_personhood_boundary__restrictive_anthropocentric_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legal_personhood_boundary__restrictive_anthropocentric_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legal_personhood_boundary__restrictive_anthropocentric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The boundary is claimed tangled_rope because both halves are present: a genuine coordination function (a determinate answer to who can be a party) and asymmetric allocation (the excluded bear costs without voice, and the capacity clause redistributes agency among born humans). Extractiveness is 0.55 at the end of the interval: substantial but not predatory, since the boundary does real work for everyone inside it. Suppression is higher at 0.68, because persistence runs through standing doctrine, criminal law, and guardianship rather than through the consent of the excluded. Theater is 0.42: the criterion announced (born humans with cognitive capacity) is not the criterion applied, as corporate personality and the presumption of capacity for born humans show, so part of the boundary's activity is ceremonial restatement rather than operative work. Accessibility collapse is 0.60: alternatives exist somewhere (rights of nature, animal standing, guardianship reform) but are closed domestically for most claimants. Resistance is 0.50: organized movements contest the line from several directions at once. The three series share one time grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point; all drift upward as claimant classes multiply and the boundary must be restated more often to hold. The identity framing of the reading (this is simply who we are as a species) is exactly the cover narrative the coordination-type guidance warns about, which is why the metrics are not tuned downward.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the boundary is determinate administration; from the pregnant person's seat it is autonomy; from the animal's or the disabled person's seat it is a wall they cannot address. The engine computes those seats from the same structure, and the divergence is the point: one rule reads as protection, as procedure, or as exclusion depending on where the seat sits.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries - pregnant persons (the autonomy allocation), reproductive healthcare providers (legal room to treat), and incorporated enterprises (stability plus the continued exclusion of rival claimants) - sit nearer the beneficiary end. Victims - cognitively disabled persons (capacity proceedings route their agency elsewhere) and non-human animals (property status, no standing) - sit near the target end with constrained or trapped exits. The excluded claimants (fetuses, ecosystems, AI) are in neither array: the reading denies them the interest-bearing status that would make them parties, and that denial is exactly what the omegas flag as contestable. Courts sit as agenda-setters bound by text and precedent, so their structural position is administrative rather than collecting.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (determinacy about who can be a party) is contested rather than dead: courts still need an answer, but it is disputed whether this answer is required. The arrangement is not a piton - it is actively maintained by seats that gain from it and actively contested by seats that lose, and its machinery keeps being rebuilt rather than run theatrically. It is not a pure snare either, because the coordination it provides is real and is not separable from its exclusions in any current legal system. The receipt surface is authored honestly as diffuse gains with prohibitive fixing cost: no single seat captures the extraction, the benefit is spread across the class of legal persons, and reconstituting the boundary would cost more than any actor could bear - a cost asymmetry, not evidence that the constraint is inert.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_boundary_location,
    'Is the contested kernel the moral criterion for personhood or the institutional settlement that applies it, and where is the disagreement between this reading and its siblings located?',
    'Run the same fact pattern (a prenatal claimant, a capacitated non-human, a non-capacitated born human) through all three readings and compare both their victim sets and their standing rules. If the readings diverge only on the moral criterion while the administrative machinery is identical, the disagreement is moral; if the machinery differs, it is institutional.',
    'If institutional, the restrictive reading is closer to a coordination solution and its extraction is administrative overhead; if moral, the boundary is a contested allocation with real losers and the tangled-rope characterization should be read against a snare floor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_boundary_location, conceptual, 'Locates the disagreement among the three legal_personhood_boundary readings.').

omega_variable(
    sibling_victim_set_shift,
    'What would the sibling readings change in the victim set and in the positions of the named stakeholders?',
    'Instantiate the same stakeholder list under developmental_potentiality_reading and under functional_capacity_reading and diff the roles.',
    'Under developmental potentiality the pregnant person moves from beneficiary toward payer and the prenatal entity enters the victim set; under functional capacity the species gate drops, so animals and AI move out of exclusion while capacity-impaired born humans lose their automatic standing. This reading is defined by holding all of those fixed in the opposite direction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_victim_set_shift, conceptual, 'Records that this story is one reading of a kernel and what the siblings would structurally change.').

omega_variable(
    capacity_clause_operative_scope,
    'Is ''with cognitive capacity'' an operative gate that can exclude born humans, or a descriptive gloss on typical functioning while birth does all the legal work?',
    'Read guardianship, competency, and end-of-life case law: if a born human without measurable capacity retains rights-holding status through a guardian but loses legal agency, the clause governs agency rather than personhood.',
    'If a gate, cognitively disabled persons are victims of personhood exclusion, not merely of agency substitution, and extraction should rise; if a gloss, the born-human criterion dominates and the capacity clause is rhetorical, which raises theater instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_clause_operative_scope, empirical, 'Whether the capacity clause gates personhood or only agency.').

omega_variable(
    corporate_person_anomaly,
    'Why does an anthropocentric boundary confer legal personality on corporations, which are neither born nor human nor capacitated?',
    'Doctrinal history of corporate personality, compared with jurisdictions that treat it as a pure aggregation of shareholder rights rather than a personhood grant.',
    'If corporate personality is irreducibly a personhood grant, the stated criterion is not the operative one and the reading''s self-description is a false summit; if it is a property-holding fiction, the anomaly is terminological and extraction should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(corporate_person_anomaly, conceptual, 'Whether corporate personality falsifies the stated boundary criterion.').

omega_variable(
    fetal_interest_without_bearer,
    'Does the prenatal entity bear costs that this reading''s victim set cannot register because the reading denies it is an interest-bearer?',
    'Compare jurisdictions with fetal homicide statutes or prenatal wrongful-death claims, where law registers a prenatal interest without granting personhood; if such intermediate structures are stable, the reading''s binary is a simplification.',
    'If a prenatal interest is real but non-personal, the victim set should include a partial-status category and the boundary is not a clean binary; if not, the exclusion from the victim set is structurally correct.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fetal_interest_without_bearer, conceptual, 'Whether the excluded prenatal entity is a cost-bearer the victim set omits.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legal_personhood_boundary__restrictive_anthropocentric_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lega_tr_t0, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(lega_tr_t6, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(lega_tr_t12, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(lega_tr_t18, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(lega_tr_t24, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(lega_tr_t30, legal_personhood_boundary__restrictive_anthropocentric_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(lega_be_t0, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(lega_be_t6, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(lega_be_t12, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(lega_be_t18, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(lega_be_t24, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(lega_be_t30, legal_personhood_boundary__restrictive_anthropocentric_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(lega_su_t0, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(lega_su_t6, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(lega_su_t12, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(lega_su_t18, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(lega_su_t24, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(lega_su_t30, legal_personhood_boundary__restrictive_anthropocentric_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legal_personhood_boundary__restrictive_anthropocentric_reading, identity_coordination).
narrative_ontology:affects_constraint(legal_personhood_boundary__restrictive_anthropocentric_reading, legal_personhood_boundary__developmental_potentiality_reading).
narrative_ontology:affects_constraint(legal_personhood_boundary__restrictive_anthropocentric_reading, legal_personhood_boundary__functional_capacity_reading).

% DUAL FORMULATION NOTE:
% The personhood boundary is one kernel with multiple readings; each reading is a separate constraint with its own epsilon, victim set, and stakeholders. This reading is linked to its siblings rather than merged with them, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
