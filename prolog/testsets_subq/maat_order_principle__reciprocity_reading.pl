% ============================================================================
% CONSTRAINT STORY: maat_order_principle__reciprocity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_maat_order_principle__reciprocity_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: maat_order_principle__reciprocity_reading
 *   human_readable: Ma'at as Reciprocal Royal Obligation (justice, stability, and distribution owed by Pharaoh)
 *   domain: ancient_history/political_philosophy/religious_studies
 *
 * SUMMARY:
 *   Ma'at is the Egyptian ordering principle that fuses truth, justice,
 *   cosmic balance, and social propriety. This story is the reciprocity
 *   reading of that kernel: the king holds his office on condition that he
 *   render Ma'at back to those who render labor and obedience to him, giving
 *   justice in the courts, stability against famine and invasion, and the
 *   distribution of fields, rations, and offerings. This is the reading that
 *   makes the king a possible defendant: his failures can be named, his
 *   legitimacy withdrawn, his heart weighed after death, and the norm turned
 *   against him by petitioners, by laments, and by priests who own the
 *   interpretation. The interval runs from the Old Kingdom consolidation to
 *   the Roman closure of the temples. Its measurements trace a slow drift in
 *   which extraction accumulates, royal practice departs from the reciprocal
 *   ideal, and the norm migrates into the temple cult and the post-mortem
 *   tribunal, becoming more universal and less politically binding.
 *
 * KEY AGENTS:
 *   - - pharaoh: Office-holder and primary collector (institutional/constrained) - receives corvee, grain, and legitimacy; bears the reciprocal obligation and the post-mortem judgment
 *   - - temple_priesthood: Interpretive beneficiary (organized/mobile) - holds exempt estates and administers the ritual that enacts the norm
 *   - - royal_officials: Administrative seat (organized/constrained) - levy the corvee, hear petitions, and take a share of what passes through their hands
 *   - - divine_tribunal: Enforcement backstop (institutional/analytical) - judges the dead by the same norm that binds the living king
 *   - - peasant_laborers: Primary bearer of corvee and tax (powerless/trapped) - depend on the reciprocal promises and can invoke them but cannot exit
 *   - - foreign_captives: Labor outside the reciprocal community (powerless/trapped) - support the ritual economy that defines them as outside it
 *   - - nonelite_women: Household labor without an interpretive seat (powerless/constrained) - carry obligations while the bench and school are closed to them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(maat_order_principle__reciprocity_reading, 0.54).
domain_priors:suppression_score(maat_order_principle__reciprocity_reading, 0.58).
domain_priors:theater_ratio(maat_order_principle__reciprocity_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(maat_order_principle__reciprocity_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(maat_order_principle__reciprocity_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(maat_order_principle__reciprocity_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(maat_order_principle__reciprocity_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(maat_order_principle__reciprocity_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(maat_order_principle__reciprocity_reading, tangled_rope).
narrative_ontology:human_readable(maat_order_principle__reciprocity_reading, "Ma'at as Reciprocal Royal Obligation (justice, stability, and distribution owed by Pharaoh)").
narrative_ontology:topic_domain(maat_order_principle__reciprocity_reading, "ancient_history/political_philosophy/religious_studies").

domain_priors:requires_active_enforcement(maat_order_principle__reciprocity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(maat_order_principle__reciprocity_reading, '60f61abe-bd90-4d7d-a4f1-47406fdef187').
narrative_ontology:cs_kernel_codification('60f61abe-bd90-4d7d-a4f1-47406fdef187', distributed).
narrative_ontology:cs_authority_grounding('60f61abe-bd90-4d7d-a4f1-47406fdef187', lineage).
narrative_ontology:cs_interpretation_layer_present('60f61abe-bd90-4d7d-a4f1-47406fdef187').
narrative_ontology:cs_reading_relation('60f61abe-bd90-4d7d-a4f1-47406fdef187', maat_order_principle__divine_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('60f61abe-bd90-4d7d-a4f1-47406fdef187', maat_order_principle__distributed_maintenance_reading, coexists_with).
narrative_ontology:cs_axiom('60f61abe-bd90-4d7d-a4f1-47406fdef187', foundational, pharaoh_subject_to_maat_reciprocity).
narrative_ontology:cs_axiom_status(pharaoh_subject_to_maat_reciprocity, holdable).
narrative_ontology:cs_axiom_grounding('60f61abe-bd90-4d7d-a4f1-47406fdef187', pharaoh_subject_to_maat_reciprocity, deontological).
narrative_ontology:cs_axiom('60f61abe-bd90-4d7d-a4f1-47406fdef187', secondary, broken_provision_releases_allegiance).
narrative_ontology:cs_axiom_status(broken_provision_releases_allegiance, holdable).
narrative_ontology:cs_axiom_grounding('60f61abe-bd90-4d7d-a4f1-47406fdef187', broken_provision_releases_allegiance, conventional).
narrative_ontology:cs_reference_frame('60f61abe-bd90-4d7d-a4f1-47406fdef187', reciprocal_kingship_under_maat).
narrative_ontology:cs_drift_state('60f61abe-bd90-4d7d-a4f1-47406fdef187', roman_egypt_temple_economy, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('60f61abe-bd90-4d7d-a4f1-47406fdef187', '').
narrative_ontology:cs_kernel_id(maat_order_principle__reciprocity_reading, maat_order_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(maat_order_principle__reciprocity_reading, pharaoh).
narrative_ontology:constraint_beneficiary(maat_order_principle__reciprocity_reading, temple_priesthood).
narrative_ontology:constraint_beneficiary(maat_order_principle__reciprocity_reading, royal_officials).
narrative_ontology:constraint_victim(maat_order_principle__reciprocity_reading, peasant_laborers).
narrative_ontology:constraint_victim(maat_order_principle__reciprocity_reading, foreign_captives).
narrative_ontology:constraint_victim(maat_order_principle__reciprocity_reading, nonelite_women).
narrative_ontology:constraint_vindicates(maat_order_principle__reciprocity_reading, royal_accountability_under_cosmic_order).
narrative_ontology:constraint_vindicates(maat_order_principle__reciprocity_reading, provision_as_condition_of_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the office whose legitimacy is stated as conditional: he must do Ma'at by hearing petitions, keeping the Nile and the granaries stable, distributing fields, rations, and offerings, and honoring the temples. He collects corvee labor, grain, and obedience through his officials. He cannot resign the office; he leaves it by death or deposition, and after death his heart is weighed like anyone's. The norm that authorizes him is the norm that can condemn him.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, pharaoh, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__reciprocity_reading, pharaoh, beneficiary).

% Performs the daily ritual that keeps Ma'at enacted: offerings, processions, recitations, and mortuary services for the dead. Holds estates exempt from corvee, receives offerings and fees, and controls the schools and courts where the norm is interpreted. Serves whichever dynasty holds the throne and accumulates land and exemptions across dynasties.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, temple_priesthood, beneficiary,
    organized, generational, mobile, national).

% Viziers, judges, nomarchs, scribes, and tax assessors who levy the corvee, hear petitions, keep the granaries, and take a share of what passes through their hands. They are held to Ma'at's standards themselves (the confessions list what an official must not have done), and their tenure depends on the king's favor and on not being exposed as unjust.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, royal_officials, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__reciprocity_reading, royal_officials, beneficiary).

% The court of the dead: Osiris presides, Thoth records, and forty-two assessors hear the confessions. It weighs the heart against the feather of Ma'at and sends the verdict to the devourer or to the blessed fields. It is the backstop of the reciprocity norm, judging kings and officials where no earthly court will, and it is itself bound to judge by Ma'at rather than by favor.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, divine_tribunal, agenda_setter,
    institutional, civilizational, analytical, universal).

% Households that farm, pay grain and labor, and depend on the reciprocal side of Ma'at: that granaries open in famine, that the strong not swallow the weak, that a petition be heard. They can invoke the norm against officials, as the Eloquent Peasant does, but they cannot leave the arrangement: tax rolls, corvee lists, and land attachment follow them, and flight is punished.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, peasant_laborers, payer,
    powerless, biographical, trapped, local).

% War captives and their descendants, settled on temple and royal estates. They stand outside the community that Ma'at's reciprocity binds, so no provision or justice is owed to them in the norm's own terms; they work the land and workshops the temples and the palace own. Their labor supports the same ritual economy that defines them as outside it.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, foreign_captives, payer,
    powerless, biographical, trapped, regional).

% Grind grain, brew, weave, work in the fields, and run the households that owe tax and labor. They can hold property and bring some claims, but the judge's bench, the scribal school, and the high cult offices are closed to them. They carry the obligations of Ma'at's households without a seat where Ma'at is interpreted.
narrative_ontology:constraint_stakeholder(maat_order_principle__reciprocity_reading, nonelite_women, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__reciprocity_reading, nonelite_women, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(maat_order_principle__reciprocity_reading, temple_priesthood).
narrative_ontology:fixing_cost_class(maat_order_principle__reciprocity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared standard of legitimate order under which the king's command, the courts' judgments, the temples' estates, and the household's obligations are all accountable to the same measure, so that surplus collection and dispute resolution are not mere force.
% TRANSFER_FUNCTION: Moves grain, labor, offerings, and obedience from households and captive estates toward the palace, the temples, and the official corps; in principle it moves back justice, stability, rations in famine, and protection from arbitrary officials.
% ABSENT_VOICES: The captive estates would object to a norm that excludes them from its reciprocity, but they stand outside the community it binds and leave no voice in the record; women would object to a bench and a school closed to them; the skeptical tradition (the harpist's songs, the man and his ba) would question whether the order is worth its cost. All are absent from the places where Ma'at is interpreted.
% DISAPPEARANCE_RATIONALE: If the reciprocal order vanished overnight, the palace would lose the terms of its legitimacy, the temple estates their charter, the courts their standard, the households their only claim on the granaries, and the dead their tribunal; the apparatus would have to be re-founded on something else, as happened partially at Amarna and fully under Christianity.
% FOUNDING_PROBLEM: How to make centralized kingship, surplus collection, and judicial authority legitimate rather than arbitrary: how to bind the king's power to obligations of justice, stability, and distribution while presenting that power as cosmic order.
% FOUNDING_PROBLEM_CORROBORATION: The palace attests it through the Instructions (Merikare's shepherd of the people), the vizier's title as priest of Ma'at, and the temple liturgies. Outside the beneficiary circle, the petition literature (the Eloquent Peasant), the laments (Ipuwer, Neferti), and the Deir el-Medina strike records attest that the reciprocal promises were understood as binding claims. No source from the captive estates attests it, and that silence is itself evidence about whom the norm bound.
narrative_ontology:disappearance_verdict(maat_order_principle__reciprocity_reading, world_rearranges).
narrative_ontology:founding_problem_status(maat_order_principle__reciprocity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(maat_order_principle__reciprocity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(maat_order_principle__reciprocity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(maat_order_principle__reciprocity_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(maat_order_principle__reciprocity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(maat_order_principle__reciprocity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(maat_order_principle__reciprocity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Time points are phase indices, not calendar years: 0 Old Kingdom consolidation, 5 First Intermediate Period, 10 Middle Kingdom, 15 New Kingdom empire, 20 Third Intermediate and Late Period, 25 Ptolemaic, 30 Roman Egypt. Extractiveness is authored as moderate and rising (0.38 to 0.54): the reciprocity norm caps what may be taken without provision, but corvee and temple estates are real, and the cap erodes as the apparatus grows. Suppression follows political centralization rather than a reinforcement cycle: 0.52 when the Old Kingdom state can command labor, 0.44 when it collapses, 0.52 to 0.57 as the Middle and New Kingdoms rebuild administration, 0.55 in the divided Late Period, 0.58 under Roman administration. Theater rises from 0.16 to 0.55 as the political content of the norm is displaced into ritual: the king still does Ma'at on the temple wall, while the reciprocal obligations are increasingly adjudicated in the afterlife tribunal and in temple courts rather than in royal governance. Claim and metrics are authored independently. I claim tangled_rope because the arrangement genuinely coordinates (courts, redistribution, famine relief, dispute settlement) while extracting (corvee, tax, captive labor) through the same structure and requiring active enforcement; the theater trajectory is a description of the case, not an adjustment of the claim.
 *
 * PERSPECTIVAL GAP:
 *   From the palace, Ma'at is the law the king fulfills and the gift he gives: order, grain, courts. From the temple, it is the ritual that must be performed and the estates that sustain it. From the villages, it is the promise that granaries open and that the strong do not swallow the weak, a promise they can invoke but not enforce. From the captive estates, it is the boundary of a community they stand outside of, receiving obligations without claims. The same norm reads as duty, ritual, protection, and exclusion depending on the seat; the engine computes the per-seat types from the power and exit data rather than from any one voice.
 *
 * DIRECTIONALITY LOGIC:
 *   The seats that receive the arrangement's material and legitimacy flows are the palace, the temple estates, and the official corps; they are declared beneficiaries and land toward the beneficiary end of d. The seats that carry corvee, tax, and household labor are the peasant households, the captive estates, and women's households; they are declared victims and land toward the target end, trapped or constrained as their exits are. The institutional override (d = 0.35) corrects a derivation that would otherwise place the king at the extreme beneficiary end: in this reading his collection is conditional on provision, his legitimacy is precisely what Ma'at can revoke, and his heart is weighed like anyone's, so his relation to the constraint is mixed rather than that of a free rider. (The tribunal shares the institutional atom and is likewise bound to judge by Ma'at.) The priesthood is mobile across dynasties and holds the interpretive office, so it sits nearer the beneficiary end than officials whose tenure is bound to the royal administration.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification discipline matters most here because Ma'at is exactly the kind of norm that flatters every reading. Read as pure coordination, it would hide the corvee and the temple estates: the norm would appear as mutual benefit when one party does the grinding and another the eating. Read as pure extraction, it would hide the real protective content: petitions were heard, granaries were opened, and the norm was invoked against officials by the powerless. The tangled_rope classification keeps both: the coordination is real and the extraction is real, through the same structure. Mandatrophy enters through the theater trajectory: by the end of the interval the political function of reciprocity has thinned while the temple economy and the post-mortem tribunal keep the form alive. Whether the reciprocal content was a genuine ceiling or a legitimating cover is recorded as an omega rather than settled here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of Ma''at lie: in whether the king can violate Ma''at at all (reciprocity vs. divine mandate), or in who bears the work of maintaining it (distributed)?',
    'Compare each reading''s predictions against the corpus: if royal failure is representable and criticized (the Admonitions, the Eloquent Peasant, the Instruction for Merikare), the reciprocity reading gains support; if the king is always already justified, the divine-mandate reading does; if the negative confessions and afterlife access extend to every soul, the distributed reading does.',
    'If the divine-mandate reading is right, pharaoh''s directionality should sit at the beneficiary extreme (d near 0.0) and no resistance is justified; if this reading is right, pharaoh is partly a target (d above 0.3) and the extraction ceiling binds. If the distributed reading is right, the beneficiary/victim split should be drawn by station rather than by proximity to the palace.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is the reciprocity reading of kernel maat_order_principle; siblings are divine_mandate_reading and distributed_maintenance_reading; the disagreement is located in the locus and revocability of the obligation.').

omega_variable(
    reciprocity_ceiling_or_cover,
    'Did Ma''at''s reciprocal promises actually cap royal and temple extraction, or did they legitimate extraction that power would have taken anyway?',
    'Compare administrative records (ration lists, corvee levies, temple estate holdings) against the normative promises (famine relief, protection of the weak, the king as shepherd), across periods of strong and weak royal accountability.',
    'If the norm capped extraction, extractiveness is moderate and the type leans toward pure coordination; if it was cover, extractiveness should rise toward the extractive range and the palace and temple seats should move to the extreme beneficiary end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reciprocity_ceiling_or_cover, empirical, 'Whether the reciprocity norm was an effective ceiling on extraction or a legitimating cover.').

omega_variable(
    afterlife_judgment_extension,
    'Is the post-mortem weighing of the heart a genuine extension of reciprocity to every soul, or a compensatory theater that leaves earthly extraction untouched?',
    'Trace the diffusion of afterlife privilege (Pyramid Texts, royal only; Coffin Texts, officials; Book of the Dead, purchasable) and compare it with the distribution of material burdens.',
    'If it is a genuine extension, the norm''s target set widens beyond the palace and suppression is ideological rather than coercive; if it is theater, the theater ratio is understated and the reciprocity reading is a legitimation of extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(afterlife_judgment_extension, conceptual, 'Whether the afterlife tribunal universalizes the reciprocity norm or compensates for its failure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(maat_order_principle__reciprocity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(maat_tr_t0, maat_order_principle__reciprocity_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(maat_tr_t5, maat_order_principle__reciprocity_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(maat_tr_t10, maat_order_principle__reciprocity_reading, theater_ratio, 10, 0.21).
narrative_ontology:measurement(maat_tr_t15, maat_order_principle__reciprocity_reading, theater_ratio, 15, 0.27).
narrative_ontology:measurement(maat_tr_t20, maat_order_principle__reciprocity_reading, theater_ratio, 20, 0.37).
narrative_ontology:measurement(maat_tr_t25, maat_order_principle__reciprocity_reading, theater_ratio, 25, 0.47).
narrative_ontology:measurement(maat_tr_t30, maat_order_principle__reciprocity_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(maat_be_t0, maat_order_principle__reciprocity_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(maat_be_t5, maat_order_principle__reciprocity_reading, base_extractiveness, 5, 0.41).
narrative_ontology:measurement(maat_be_t10, maat_order_principle__reciprocity_reading, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(maat_be_t15, maat_order_principle__reciprocity_reading, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(maat_be_t20, maat_order_principle__reciprocity_reading, base_extractiveness, 20, 0.51).
narrative_ontology:measurement(maat_be_t25, maat_order_principle__reciprocity_reading, base_extractiveness, 25, 0.53).
narrative_ontology:measurement(maat_be_t30, maat_order_principle__reciprocity_reading, base_extractiveness, 30, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(maat_su_t0, maat_order_principle__reciprocity_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(maat_su_t5, maat_order_principle__reciprocity_reading, suppression_requirement, 5, 0.44).
narrative_ontology:measurement(maat_su_t10, maat_order_principle__reciprocity_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(maat_su_t15, maat_order_principle__reciprocity_reading, suppression_requirement, 15, 0.57).
narrative_ontology:measurement(maat_su_t20, maat_order_principle__reciprocity_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(maat_su_t25, maat_order_principle__reciprocity_reading, suppression_requirement, 25, 0.54).
narrative_ontology:measurement(maat_su_t30, maat_order_principle__reciprocity_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(maat_order_principle__reciprocity_reading, identity_coordination).
narrative_ontology:affects_constraint(maat_order_principle__reciprocity_reading, maat_order_principle__divine_mandate_reading).
narrative_ontology:affects_constraint(maat_order_principle__reciprocity_reading, maat_order_principle__distributed_maintenance_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel maat_order_principle: this reciprocity reading (the king bound by mutual obligation), the divine_mandate_reading (Ma'at flows through Pharaoh, who embodies it and cannot violate it by definition), and the distributed_maintenance_reading (every station maintains order through proper conduct). The family shares a kernel but not an epsilon: the divine-mandate reading places the king at the pure-beneficiary extreme, this reading places him partly on the target side, and the distributed reading spreads obligations across stations.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(maat_order_principle__reciprocity_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
