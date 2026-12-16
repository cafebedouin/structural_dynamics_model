% ============================================================================
% CONSTRAINT STORY: dignity_kernel__imago_dei_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignity_kernel__imago_dei_reading, []).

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
 *   constraint_id: dignity_kernel__imago_dei_reading
 *   human_readable: Imago Dei Dignity Reading (inviolable Triune image, equal prior to capability)
 *   domain: theological ethics / technology governance / philosophical anthropology
 *
 * SUMMARY:
 *   This story is one reading of the dignity kernel. It holds that human
 *   dignity consists in being the inviolable image of the Triune God, equal
 *   in every person prior to any capability, and it derives from that claim a
 *   normative order in which AI must remain a tool subordinate to the human
 *   person, enhancement and superintelligence are rejected as violations of
 *   created order, and any human subjected to technocratic reduction or
 *   transhumanist transformation counts as wronged. The reading is
 *   instantiated in the teaching authority of the churches, in the
 *   communities that receive it, and in the institutions that carry it into
 *   bioethics and technology governance. The sibling readings of the same
 *   kernel (autonomy rights and posthumanist) are separate constraints, not
 *   perspectives inside this one. The claimed type (tangled rope) and the
 *   authored metrics are independent facts: the claim states what I believe
 *   structurally true, the metrics what I believe descriptively true; the
 *   engine, not this file, computes the per-seat classification.
 *
 * KEY AGENTS:
 *   - ecclesial_magisterium: agenda setter and institutional collector (institutional/constrained) - administers the reading and converts it into doctrine
 *   - faith_communities: primary beneficiary (organized/constrained) - receive orientation and belonging
 *   - image_bearers_without_capability: protected beneficiary (powerless/trapped) - receive a status not contingent on capacity
 *   - dissenting_believers, sexual_minority_believers, women_under_reproductive_authority: payers (moderate or powerless/constrained) - bear doctrinal authority over conscience and bodies
 *   - terminally_ill_seeking_aid_in_dying: payer nearest full target (powerless/trapped) - bears the legal and moral bar on assistance in dying
 *   - enhancement_seekers: payer (moderate/mobile) - bear the categorical rejection of transformation
 *   - non_christian_citizens: payer (organized/constrained) - subject to laws shaped by an anthropology they do not share
 *   - ai_development_labs: payer (institutional/mobile) - bear the normative limits on AI and enhancement
 *   - transhumanist_advocates: excluded (organized/mobile) - denied a seat in the reading's moral deliberation
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - compares protections and costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignity_kernel__imago_dei_reading, 0.55).
domain_priors:suppression_score(dignity_kernel__imago_dei_reading, 0.55).
domain_priors:theater_ratio(dignity_kernel__imago_dei_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignity_kernel__imago_dei_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignity_kernel__imago_dei_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(dignity_kernel__imago_dei_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignity_kernel__imago_dei_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(dignity_kernel__imago_dei_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignity_kernel__imago_dei_reading, tangled_rope).
narrative_ontology:human_readable(dignity_kernel__imago_dei_reading, "Imago Dei Dignity Reading (inviolable Triune image, equal prior to capability)").
narrative_ontology:topic_domain(dignity_kernel__imago_dei_reading, "theological ethics / technology governance / philosophical anthropology").

domain_priors:requires_active_enforcement(dignity_kernel__imago_dei_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignity_kernel__imago_dei_reading, 'beba35a7-d3de-4cbd-8b46-80e67b91442b').
narrative_ontology:cs_kernel_codification('beba35a7-d3de-4cbd-8b46-80e67b91442b', fixed_text).
narrative_ontology:cs_authority_grounding('beba35a7-d3de-4cbd-8b46-80e67b91442b', lineage).
narrative_ontology:cs_interpretation_layer_present('beba35a7-d3de-4cbd-8b46-80e67b91442b').
narrative_ontology:cs_reading_relation('beba35a7-d3de-4cbd-8b46-80e67b91442b', dignity_kernel__autonomy_rights_reading, influences).
narrative_ontology:cs_reading_relation('beba35a7-d3de-4cbd-8b46-80e67b91442b', dignity_kernel__posthumanist_reading, forecloses).
narrative_ontology:cs_axiom('beba35a7-d3de-4cbd-8b46-80e67b91442b', foundational, dignity_grounded_in_divine_image_not_capacity).
narrative_ontology:cs_axiom_status(dignity_grounded_in_divine_image_not_capacity, holdable).
narrative_ontology:cs_axiom_grounding('beba35a7-d3de-4cbd-8b46-80e67b91442b', dignity_grounded_in_divine_image_not_capacity, theological).
narrative_ontology:cs_axiom('beba35a7-d3de-4cbd-8b46-80e67b91442b', foundational, created_order_bounds_technological_transformation).
narrative_ontology:cs_axiom_status(created_order_bounds_technological_transformation, holdable).
narrative_ontology:cs_axiom_grounding('beba35a7-d3de-4cbd-8b46-80e67b91442b', created_order_bounds_technological_transformation, theological).
narrative_ontology:cs_reference_frame('beba35a7-d3de-4cbd-8b46-80e67b91442b', trinitarian_image_anthropology).
narrative_ontology:cs_drift_state('beba35a7-d3de-4cbd-8b46-80e67b91442b', technocratic_enhancement_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('beba35a7-d3de-4cbd-8b46-80e67b91442b', '').
narrative_ontology:cs_kernel_id(dignity_kernel__imago_dei_reading, dignity_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignity_kernel__imago_dei_reading, ecclesial_magisterium).
narrative_ontology:constraint_beneficiary(dignity_kernel__imago_dei_reading, faith_communities).
narrative_ontology:constraint_beneficiary(dignity_kernel__imago_dei_reading, image_bearers_without_capability).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, dissenting_believers).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, sexual_minority_believers).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, women_under_reproductive_authority).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, terminally_ill_seeking_aid_in_dying).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, enhancement_seekers).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, non_christian_citizens).
narrative_ontology:constraint_victim(dignity_kernel__imago_dei_reading, ai_development_labs).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and interprets the doctrinal tradition. Its standing depends on being the legitimate reader of what the image of God means, and it turns that reading into teaching, canon law, and sometimes civil law. It receives legitimacy and institutional authority from the arrangement; revising the teaching would cost it the authority that depends on the teaching being stable.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, ecclesial_magisterium, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(dignity_kernel__imago_dei_reading, ecclesial_magisterium, beneficiary).

% Live inside the reading: worship, moral formation, and a community that treats each member as worth something independent of usefulness. They receive orientation and belonging. Leaving is possible but expensive in family, identity, and social terms, so most stay even when they disagree.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, faith_communities, beneficiary,
    organized, generational, constrained, regional).

% Infants, the cognitively disabled, the unconscious, and the dying. They cannot argue for their own worth or repay anyone. The reading gives them standing before and apart from capacity, which is the one thing that protects them from being ranked by usefulness. They do not choose the arrangement; others hold it on their behalf.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, image_bearers_without_capability, beneficiary,
    powerless, biographical, trapped, local).

% Hold a different reading, or none, but often remain inside the community for family, sacramental, or cultural reasons. They meet doctrinal discipline, restricted ministry, and conscience costs. They can leave, and some do, but exit is expensive.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, dissenting_believers, payer,
    moderate, biographical, constrained, regional).

% Their bodies and relationships are judged by teaching they did not write. They face exclusion from sacraments, from marriage as the community defines it, and sometimes from family. Exit exists, and many take it, but it costs identity and belonging.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, sexual_minority_believers, payer,
    moderate, biographical, constrained, national).

% Their medical and reproductive decisions are bounded by teaching enforced by institutions they may not control. Access to contraception, abortion, and some fertility treatment depends on other people's theology. They carry the costs in bodily and economic terms.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, women_under_reproductive_authority, payer,
    powerless, biographical, constrained, national).

% Are dying and want control over how it ends. Where the reading shapes law, assistance in dying is barred, so they bear prolonged suffering and loss of control. There is no exit from mortality and little from the legal regime.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, terminally_ill_seeking_aid_in_dying, payer,
    powerless, immediate, trapped, national).

% Want cognitive or biological improvement, or already pursue it. The reading rejects the aim as a violation of created order, so they meet moral condemnation and regulatory limits. They can move to friendlier jurisdictions or recast the aim as therapy.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, enhancement_seekers, payer,
    moderate, biographical, mobile, global).

% Live under laws and public norms shaped by an anthropology they do not share. They gain some of its protections (status independent of capacity in law) and carry costs where it restricts medical options. Leaving the political community is expensive.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, non_christian_citizens, payer,
    organized, biographical, constrained, national).

% Build and deploy AI systems. The reading tells them AI must stay a tool ordered to human persons and rules out superintelligence or human-enhancement goals. They carry compliance and legitimation costs. They can relocate or reframe their work, so they are not stuck.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, ai_development_labs, payer,
    institutional, immediate, mobile, global).

% Argue that people should be free to transform themselves and that machine superintelligence is continuous with flourishing. The reading denies the premise and does not admit them to its moral deliberation. They can speak in the public square but not from inside the reading's framework.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, transhumanist_advocates, excluded,
    organized, generational, mobile, global).

% Study the doctrine as one anthropology among others. They neither collect from nor pay for it; they compare what it protects and what it costs across traditions.
narrative_ontology:constraint_stakeholder(dignity_kernel__imago_dei_reading, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignity_kernel__imago_dei_reading, ecclesial_magisterium).
narrative_ontology:fixing_cost_class(dignity_kernel__imago_dei_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a moral status that does not depend on capability, so that infants, the cognitively disabled, the unconscious, and the dying are not ranked by usefulness; and coordinates a shared limit on what may be done to a person in the pursuit of improvement.
% TRANSFER_FUNCTION: Moves legitimacy and authority to the interpretive institution, and compliance and bodily or conscience costs from the payer seats; adherents receive orientation, ritual, and community.
% ABSENT_VOICES: Transhumanist and posthumanist advocates are excluded from the reading's community of deliberation by its own definition; AI systems have no seat at all under the tool framing; and those who left the community are absent from official accounts. The excluded seats would argue for an open human future and for moral consideration of non-human minds.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the magisterium's authority, the faith communities' moral orientation, the bioethical frameworks that invoke the doctrine, and the protections it provides to those without capacity would all reorganize; the payer seats would gain exits; the excluded transhumanist voice would enter. The world would not stay the same.
% FOUNDING_PROBLEM: How to ground equal and inviolable worth for persons who cannot reciprocate or prove their worth, and how to set a limit on what may be done to human beings in the pursuit of improvement.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by disability-rights scholars and clinicians who invoke the doctrine at the bedside, and by comparative historians of the dignity concept. Secular rights frameworks corroborate that the problem is live while attributing its solution to other grounds; critics (sexual minority believers, women's health advocates, transhumanists) corroborate the problem's cost side. No corroboration comes solely from the magisterium.
narrative_ontology:disappearance_verdict(dignity_kernel__imago_dei_reading, world_rearranges).
narrative_ontology:founding_problem_status(dignity_kernel__imago_dei_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignity_kernel__imago_dei_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dignity_kernel__imago_dei_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dignity_kernel__imago_dei_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignity_kernel__imago_dei_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignity_kernel__imago_dei_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignity_kernel__imago_dei_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.55): the constraint delivers a genuine coordination service but also transfers authority and compliance from many seats to the interpretive institution. Suppression is 0.55: doctrinal discipline, family pressure, and in some jurisdictions civil law rather than physical coercion; in plural societies exit exists but is costly. Theater is 0.30 and rising across the interval: the ritual and bureaucratic maintenance of the claim grows relative to its functional grip as the surrounding society secularizes. Accessibility collapse is 0.45: alternative anthropologies are available and increasingly so. Resistance is 0.55: dissenters, sexual minorities, women under reproductive authority, the dying who seek aid, transhumanists, and secular citizens contest it, while adherents defend it. All temporal series share one grid (0, 20, 40, 60, 80, 100) so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the constraint is a coordination: it protects the vulnerable and orients a community. From the payer seats the same structure appears as extraction: decisions about their bodies, consciences, and life endings are made under an authority they do not share. From the excluded seat it appears as a closed boundary. The engine computes these divergences from the structural data; this file does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The magisterium is a beneficiary (low d): it collects legitimacy and authority from the constraint. Faith communities are beneficiaries: they receive orientation and belonging. Image bearers without capability are the protected beneficiaries: the constraint's central service is to give them standing they cannot claim for themselves. The payer seats sit toward the target end: dissenting believers, sexual minority believers, women under reproductive authority, the terminally ill seeking aid in dying, enhancement seekers, non-Christian citizens, and AI developers bear the costs of a normative order they did not author. The dying seat is nearest full target (powerless, trapped, immediate horizon). AI developers are institutional but mobile, so their effective extraction is damped relative to their nominal power. Transhumanist advocates are excluded rather than coordinated; their exclusion is part of how the reading maintains its boundary. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already carry the structural information.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not clearly outlived its function: the founding problem (grounding worth without capacity) remains live, and the protection delivered to image bearers without capability is real. But the institutional form shows drift: theater ratio rises while suppression falls, the signature of a constraint whose enforcement capacity is declining while its maintenance becomes more performative. Classifying it as a tangled rope prevents two mislabels: the pure-extraction label (snare) would erase the genuine coordination service, and the pure-coordination label (rope) would erase the authority transferred to the magisterium and the costs borne by dissenters. mandatrophy_resolved is not declared.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does this reading diverge structurally from the autonomy_rights_reading and the posthumanist_reading of the same dignity kernel?',
    'Generate the sibling readings as separate epsilon-invariant constraints and compare their beneficiary and victim sets and their directionality derivations seat by seat.',
    'If the readings diverge only in grounding narrative but converge on the same victim set and extraction profile, the kernel does less structural work than the contest suggests; if they diverge on victim sets, the kernel is a genuine multi-constraint generator.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement across readings of the dignity kernel.').

omega_variable(
    coordination_extraction_separability,
    'Is the protection of capability-independent status separable from the magisterial authority that administers it?',
    'Compare secular and religious institutions that uphold capability-independent dignity (disability-rights frameworks, rights charters) on whether they deliver comparable protection with lower extraction.',
    'If separable, the doctrinal authority is extraction riding on a genuine coordination function; if inseparable, the measured extraction is part of the coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the protection and the authority that administers it are structurally separable.').

omega_variable(
    capability_priority_practice_gap,
    'Though the reading declares dignity prior to capability, do its own institutions operate capability rankings in practice (for example quality-of-life reasoning at the bedside)?',
    'Audit clinical and pastoral decision records where the reading''s institutions participate.',
    'If practice reintroduces capability ranking, the reading''s distinctive claim is partly theatrical and the theater ratio is higher than measured.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capability_priority_practice_gap, empirical, 'Gap between the declared priority of status over capacity and institutional practice.').

omega_variable(
    suppression_mechanism,
    'Is the suppression this constraint exercises structural (legal, economic, familial barriers) or internalized (conscience formation, identity fusion)?',
    'Post-exit trajectory of those who leave: if the weight persists after the community''s authority is removed, it is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and the payer seats sit nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    public_reason_legitimacy,
    'May a theological anthropology constrain public technology governance in a plural society, or must its claims be translated into public reason before they bind non-adherents?',
    'Normative deliberation, not empirical resolution.',
    'If translation is required, the non_christian_citizens seat moves toward the beneficiary end because the constraint''s substance becomes shareable; if not, it remains a target relationship.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(public_reason_legitimacy, preference, 'Legitimacy of theological premises in plural governance.').

omega_variable(
    tool_subordination_stability,
    'Is the settlement that AI remains a tool stable, or does it erode as AI systems acquire capacities that press the person/tool boundary?',
    'Longitudinal tracking of whether AI systems acquire any moral-patient status in law and in the reading''s own doctrinal development.',
    'If the boundary erodes, the excluded seat becomes a live claimant and the beneficiary/victim map shifts.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tool_subordination_stability, conceptual, 'Stability of the tool/person boundary the reading depends on.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignity_kernel__imago_dei_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignity_kernel__imago_dei_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(dign_tr_t20, dignity_kernel__imago_dei_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(dign_tr_t40, dignity_kernel__imago_dei_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(dign_tr_t60, dignity_kernel__imago_dei_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(dign_tr_t80, dignity_kernel__imago_dei_reading, theater_ratio, 80, 0.3).
narrative_ontology:measurement(dign_tr_t100, dignity_kernel__imago_dei_reading, theater_ratio, 100, 0.3).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignity_kernel__imago_dei_reading, base_extractiveness, 0, 0.68).
narrative_ontology:measurement(dign_be_t20, dignity_kernel__imago_dei_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(dign_be_t40, dignity_kernel__imago_dei_reading, base_extractiveness, 40, 0.68).
narrative_ontology:measurement(dign_be_t60, dignity_kernel__imago_dei_reading, base_extractiveness, 60, 0.63).
narrative_ontology:measurement(dign_be_t80, dignity_kernel__imago_dei_reading, base_extractiveness, 80, 0.58).
narrative_ontology:measurement(dign_be_t100, dignity_kernel__imago_dei_reading, base_extractiveness, 100, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignity_kernel__imago_dei_reading, suppression_requirement, 0, 0.82).
narrative_ontology:measurement(dign_su_t20, dignity_kernel__imago_dei_reading, suppression_requirement, 20, 0.85).
narrative_ontology:measurement(dign_su_t40, dignity_kernel__imago_dei_reading, suppression_requirement, 40, 0.8).
narrative_ontology:measurement(dign_su_t60, dignity_kernel__imago_dei_reading, suppression_requirement, 60, 0.7).
narrative_ontology:measurement(dign_su_t80, dignity_kernel__imago_dei_reading, suppression_requirement, 80, 0.6).
narrative_ontology:measurement(dign_su_t100, dignity_kernel__imago_dei_reading, suppression_requirement, 100, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignity_kernel__imago_dei_reading, identity_coordination).
narrative_ontology:affects_constraint(dignity_kernel__imago_dei_reading, dignity_kernel__autonomy_rights_reading).
narrative_ontology:affects_constraint(dignity_kernel__imago_dei_reading, dignity_kernel__posthumanist_reading).

% DUAL FORMULATION NOTE:
% The dignity_kernel decomposes into three readings held as separate constraints: imago_dei (this file), autonomy_rights, and posthumanist. They share a kernel but not an epsilon: this reading grounds worth in a given divine image and treats transformation as violation; the autonomy reading grounds it in rational self-legislation and admits consensual transformation; the posthumanist reading treats the human limit itself as contingent. The family is linked by affects_constraints edges; no reading is a measurement parameter of another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
