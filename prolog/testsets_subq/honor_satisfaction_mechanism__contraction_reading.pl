% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_mechanism__contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [CONTRACTED]
% ============================================================================

:- module(constraint_honor_satisfaction_mechanism__contraction_reading, []).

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
 *   constraint_id: honor_satisfaction_mechanism__contraction_reading
 *   human_readable: Honor Satisfaction Through Ritual Combat (the Duel)
 *   domain: historical/legal/normative
 *
 * SUMMARY:
 *   The honor-satisfaction mechanism is the cluster of norms, courts of
 *   honor, seconds, and ritual combat through which European elites settled
 *   insults by risking death. This file instantiates the contraction reading
 *   of the honor_satisfaction_mechanism kernel: the duel was not merely made
 *   rare or illegal but evacuated from the space of the thinkable, so that a
 *   challenge ceased to be a move anyone could make in earnest. The reading
 *   does not deny that men fought after 1850; it denies that the practice
 *   retained its ontological footing, because the honor it was supposed to
 *   satisfy ceased to be the kind of thing combat could satisfy. Metrics are
 *   authored for the standing arrangement under contest (the honor
 *   mechanism), assessed by this reading's lights, not for the post-dueling
 *   settlement. Base properties record the mechanism at its mature operation
 *   (roughly 1750-1800); the measurement series traces its evacuation on one
 *   shared grid, where interval units are years since 1650 (t=0 is 1650,
 *   t=300 is 1950).
 *
 * KEY AGENTS:
 *   - honor_courts_and_seconds: administrators of the code (organized/constrained) - certify satisfaction and decide who must fight
 *   - aristocratic_officer_class: primary beneficiary (powerful/constrained) - collects deference, office, and marriage eligibility from the honor economy
 *   - duelists: primary target (moderate/identity_locked) - bear lethal risk and cannot refuse without ceasing to be who they are
 *   - refusing_gentlemen: target (moderate/trapped) - punished exclusion is the code's proof of force
 *   - women_of_honor_households: target and excluded seat (powerless/constrained) - bear widowhood and spillover without standing
 *   - sovereign_state: ambivalent administrator (institutional/constrained) - tolerates, prosecutes, and depends on the same honor
 *   - anti_dueling_moralists: excluded voice (organized/mobile) - formally outside the courts of honor, publicly legible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_mechanism__contraction_reading, 0.6).
domain_priors:suppression_score(honor_satisfaction_mechanism__contraction_reading, 0.68).
domain_priors:theater_ratio(honor_satisfaction_mechanism__contraction_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__contraction_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__contraction_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__contraction_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__contraction_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_mechanism__contraction_reading, tangled_rope).
narrative_ontology:human_readable(honor_satisfaction_mechanism__contraction_reading, "Honor Satisfaction Through Ritual Combat (the Duel)").
narrative_ontology:topic_domain(honor_satisfaction_mechanism__contraction_reading, "historical/legal/normative").

domain_priors:requires_active_enforcement(honor_satisfaction_mechanism__contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_mechanism__contraction_reading, '33a8f654-6d59-4b5e-8d67-d97b235edf25').
narrative_ontology:cs_kernel_codification('33a8f654-6d59-4b5e-8d67-d97b235edf25', distributed).
narrative_ontology:cs_authority_grounding('33a8f654-6d59-4b5e-8d67-d97b235edf25', practice).
narrative_ontology:cs_interpretation_layer_present('33a8f654-6d59-4b5e-8d67-d97b235edf25').
narrative_ontology:cs_reading_relation('33a8f654-6d59-4b5e-8d67-d97b235edf25', honor_satisfaction_mechanism__decline_reading, coexists_with).
narrative_ontology:cs_reading_relation('33a8f654-6d59-4b5e-8d67-d97b235edf25', honor_satisfaction_mechanism__composite_reading, influences).
narrative_ontology:cs_axiom('33a8f654-6d59-4b5e-8d67-d97b235edf25', foundational, dueling_became_categorically_unavailable).
narrative_ontology:cs_axiom_status(dueling_became_categorically_unavailable, holdable).
narrative_ontology:cs_axiom_grounding('33a8f654-6d59-4b5e-8d67-d97b235edf25', dueling_became_categorically_unavailable, empirically_contingent).
narrative_ontology:cs_axiom('33a8f654-6d59-4b5e-8d67-d97b235edf25', secondary, legal_prohibition_followed_rather_than_caused_the_collapse).
narrative_ontology:cs_axiom_status(legal_prohibition_followed_rather_than_caused_the_collapse, holdable).
narrative_ontology:cs_axiom_grounding('33a8f654-6d59-4b5e-8d67-d97b235edf25', legal_prohibition_followed_rather_than_caused_the_collapse, empirically_contingent).
narrative_ontology:cs_reference_frame('33a8f654-6d59-4b5e-8d67-d97b235edf25', honor_satisfaction_ontology_intact).
narrative_ontology:cs_drift_state('33a8f654-6d59-4b5e-8d67-d97b235edf25', contemporary, gap(axiom_overriding, severe, false)).
narrative_ontology:cs_created_at('33a8f654-6d59-4b5e-8d67-d97b235edf25', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_mechanism__contraction_reading, honor_satisfaction_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_mechanism__contraction_reading, aristocratic_officer_class).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__contraction_reading, duelists).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__contraction_reading, refusing_gentlemen).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__contraction_reading, women_of_honor_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convene when a challenge is issued: they fix the terms, choose the weapons, decide whether an insult requires a meeting or admits of an apology, and certify that satisfaction has been given. They administer the code and gain standing from the office. Their judgment can be contested only by another court of honor, and leaving the role means leaving the profession of honor entirely.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, honor_courts_and_seconds, agenda_setter,
    organized, biographical, constrained, national).

% Collects deference, preferment, command appointments, and marriage eligibility from the honor economy the duel sustains. Its members staff the courts of honor, protect their sons and clients, and treat the code as the guarantee of their station. An individual can retreat to an estate or the church, but the class cannot leave the code without ceasing to be the class it is.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, aristocratic_officer_class, beneficiary,
    powerful, generational, constrained, national).

% Stand at the barrier when challenged. Their honor identity is the thing at stake, and declining means becoming someone else: no commission, no credit, no marriage, no political standing. They are often young, often in debt, and often less skilled with the weapon than the man who chose it. Refusal is technically possible and practically requires abandoning the person they understand themselves to be.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, duelists, payer,
    moderate, biographical, identity_locked, national).

% Decline the challenge on religious or prudential grounds and are then read out of society: no access to office, courts of honor that will not certify them, public advertisement as cowards. Their refusal is what the code must punish to remain credible, and their punishment is the code's proof of force. They have already exited the honor economy and are trapped in the consequences of that exit.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, refusing_gentlemen, payer,
    moderate, biographical, trapped, national).

% Have no standing to give or receive satisfaction and no voice in the courts of honor, yet bear the widowhood, the dependents' shame, the estate transfers, and the reputational spillover of their men's meetings. Their labor sustains the households that make honor-bearing possible. Exit from the household is legal but entails losing property and status.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, women_of_honor_households, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_mechanism__contraction_reading, women_of_honor_households, excluded).

% Tolerates the duel for centuries while officially condemning it, prosecutes it selectively, and simultaneously requires honor of its officer corps. Its courts are the rival venue for the disputes the duel resolves and its penal codes the rival authority. It cannot exit the honor economy it depends on for command, and it cannot fully suppress the mechanism it competes with.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, sovereign_state, agenda_setter,
    institutional, generational, constrained, national).

% Clergy, jurists, journalists, and bereaved families who denounce the duel as murder and the honor it serves as vanity. Their arguments are formally excluded from the courts of honor but circulate publicly and become increasingly legible to the young men who would otherwise fight. They do not set the code's agenda; they change the audience for it.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__contraction_reading, anti_dueling_moralists, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_mechanism__contraction_reading, aristocratic_officer_class).
narrative_ontology:fixing_cost_class(honor_satisfaction_mechanism__contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a ritualized, enforceable way to settle disputes of honor among equals where no trusted superior court exists: it fixes who has been wronged, what satisfaction is owed, and when the matter is closed, containing feuds into single meetings and generating shared reputational information about who can be challenged and who must be attended to.
% TRANSFER_FUNCTION: Moves risk of violence onto the men who stand (often the young and the less powerful), moves deference and office toward the class that administers the code, and moves the burden of proof of courage onto anyone who wants to be believed. Status flows from the man who declines to the man who fights; standing flows from the fighters to the courts that judge them.
% ABSENT_VOICES: Women, servants, the poor who cannot afford pistols or seconds, and men who refuse on religious grounds are outside the courts of honor: the first are dependents without standing, the second have no honor to satisfy, the third cannot afford the meeting, the fourth are advertised as cowards. Anti-dueling clergy and jurists speak publicly but are never answered inside the code's own forum.
% DISAPPEARANCE_RATIONALE: At the mechanism's height, arrangements plainly depend on it: courts of honor, officer cohesion, marriage markets, and the containment of feuds would all have to be rebuilt if it vanished overnight, so the aristocratic seats attest world_rearranges. The contraction reading itself holds that by 1900 the functions had already migrated into civil courts, reputation markets, and bureaucratic hierarchy, so the final disappearance ratified a rearrangement rather than causing one, which the abolitionist and historiographic seats attest as world_unchanged. The parties dispute which description applies, so the verdict is contested rather than either clean value.
% FOUNDING_PROBLEM: How can a man of standing who has been insulted obtain satisfaction and keep his credit, without a superior court he can trust and without endless feud?
% FOUNDING_PROBLEM_CORROBORATION: The aristocratic and officer seats attest the problem as live through 1914, and historians working outside the dueling class (Kiernan, Nye, Frevert, Hughes) document honor's persistence in the German and Italian officer corps. Historians in the civilizing-process tradition (Elias and successors) and legal historians of defamation attest that the problem was dissolved rather than solved, absorbed by libel actions and professional reputation. No seat inside the code ever attested that its own problem was dead, which is the expected signature of a self-serving genealogy.
narrative_ontology:disappearance_verdict(honor_satisfaction_mechanism__contraction_reading, contested).
narrative_ontology:founding_problem_status(honor_satisfaction_mechanism__contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_mechanism__contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_mechanism__contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_mechanism__contraction_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_mechanism__contraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_satisfaction_mechanism__contraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_satisfaction_mechanism__contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.60 at maturity) because the mechanism imposed lethal risk on the men who stood and social death on the men who refused. Suppression is higher (0.68) because participation was enforced by courts of honor, military discipline, and credible exclusion rather than by enthusiasm. Theater is moderate at maturity (0.32) and rises across the interval to 0.70 as the surviving apparatus is maintained with diminishing function; the contraction reading reads that rise not as ordinary decay but as the hollowing visible before the category collapsed. Accessibility collapse is middling (0.55): courts, apology, and arbitration were real alternatives for centuries, which is exactly why the contraction is interesting - the alternatives existed long before the category changed, so availability cannot explain the timing. Resistance is real but never decisive (0.35): anti-dueling argument was old and well known long before the practice became unthinkable, which is this reading's central evidence against the suppression story. Claim and metrics are authored independently; tangled_rope is claimed on the structural record (coordination function plus asymmetric extraction plus active enforcement), not derived from these scores.
 *
 * PERSPECTIVAL GAP:
 *   From the seats that administer the code, the duel is a service: it protects reputation, contains feuds, and certifies who may be trusted. From the seats that stand, the same structure converts their bodies and social lives into the credibility of other men's honor. The engine computes this divergence from power, exit, and role; the story does not adjudicate it. The notable asymmetry is that the beneficiary class and the target class are drawn from the same nominal gentry: the gap is not between classes but within one, split by age, wealth, and office.
 *
 * DIRECTIONALITY LOGIC:
 *   aristocratic_officer_class is declared beneficiary: it collects deference, office, and marriage eligibility without standing in proportion to its stake. duelists, refusing_gentlemen, and women_of_honor_households are declared victims: they bear lethal risk, exclusion, and dependency costs. Exit modulation does the differentiating work. Duelists are identity_locked (refusal requires becoming someone else), refusing gentlemen are trapped (refusal has already been sentenced), households are constrained (legal exit at ruinous cost), while the beneficiary class is merely constrained and the moralists are mobile. No explicit overrides are authored, because the declarations plus exit options already separate the seats that a single power atom would otherwise flatten.
 *
 * MANDATROPHY ANALYSIS:
 *   The danger here is mislabeling a real coordination function as pure extraction, or the reverse. The honor mechanism did solve a genuine problem - dispute settlement and credible commitment without a trusted superior court - and the contraction reading does not deny it. What it denies is that persistence can be explained by function: by 1850 the function was largely available elsewhere (courts, police, press, professional hierarchy) while the apparatus persisted on identity and inertia. The coordination record keeps the classification from collapsing into snare, and the extraction record (the dead duelists are not a rounding error) keeps it from collapsing into rope. The mandate - honor - outlived its satisfaction technology, and then the mandate itself dissolved; the contraction is the dissolution of the mandate, not the defeat of the technology.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    category_collapse_versus_frequency_decline,
    'Was the duel evacuated from the space of the thinkable, or did it merely decline to fringe frequency?',
    'Compare challenge records, courts-of-honor minutes, and the disappearance of dueling discourse in the press against raw duel counts across the same decades; a category shift should show as a collapse in challenge utterances before the last duels are fought.',
    'If frequency decline accounts for the record, this story should be reclassified under the decline reading and its extractiveness measured on the same scale as other declining practices; if challenges vanish before duels do, the contraction reading''s account of a category shift is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(category_collapse_versus_frequency_decline, conceptual, 'Whether the disappearance was categorical or gradual.').

omega_variable(
    regional_staggering_of_unthinkability,
    'Was the category collapse simultaneous across Europe, or staggered by region and institution?',
    'Regional comparison of dueling records and honor-court activity: Britain after 1850, France after 1870, the German officer corps down to 1918, and the surviving academic Mensur.',
    'If the collapse is staggered, this reading is scope-limited and the mechanism''s later persistence in the German officer corps should be modeled as a separate constraint rather than folded into one contraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(regional_staggering_of_unthinkability, empirical, 'Whether the contraction was one event or a staggered regional sequence.').

omega_variable(
    prohibition_causality,
    'Did legal prohibition and moral campaigns cause the collapse, or ratify it?',
    'Timing comparison between penal bans, prosecutions, and the actual disappearance of challenges; if bans long preceded the collapse without effect, prohibition is not the cause.',
    'If prohibition was causal, the constraint is better read as a snare defeated by suppression and the suppression metric should dominate its classification; if prohibitions were ineffective until the category shifted, the contraction reading''s ordering stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(prohibition_causality, empirical, 'Whether suppression or category change did the work.').

omega_variable(
    honor_ontology_migration,
    'Did the honor ontology dissolve, or migrate into successor forms such as dignity, professional reputation, and military honor?',
    'Trace the vocabulary of satisfaction into defamation law, professional ethics codes, and military disciplinary honor after 1900.',
    'If honor migrated, the founding problem remains live in another vehicle and the displacement is a re-instantiation rather than a disappearance; if the vocabulary emptied, the contraction is terminal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_ontology_migration, conceptual, 'Whether honor dissolved or migrated into successor forms.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_mechanism__contraction_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(hono_tr_t50, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 50, 0.26).
narrative_ontology:measurement(hono_tr_t100, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 100, 0.3).
narrative_ontology:measurement(hono_tr_t150, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 150, 0.38).
narrative_ontology:measurement(hono_tr_t200, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 200, 0.52).
narrative_ontology:measurement(hono_tr_t250, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 250, 0.62).
narrative_ontology:measurement(hono_tr_t300, honor_satisfaction_mechanism__contraction_reading, theater_ratio, 300, 0.7).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 0, 0.54).
narrative_ontology:measurement(hono_be_t50, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 50, 0.6).
narrative_ontology:measurement(hono_be_t100, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 100, 0.62).
narrative_ontology:measurement(hono_be_t150, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 150, 0.58).
narrative_ontology:measurement(hono_be_t200, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 200, 0.42).
narrative_ontology:measurement(hono_be_t250, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 250, 0.22).
narrative_ontology:measurement(hono_be_t300, honor_satisfaction_mechanism__contraction_reading, base_extractiveness, 300, 0.1).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(hono_su_t50, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 50, 0.58).
narrative_ontology:measurement(hono_su_t100, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 100, 0.66).
narrative_ontology:measurement(hono_su_t150, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 150, 0.72).
narrative_ontology:measurement(hono_su_t200, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 200, 0.6).
narrative_ontology:measurement(hono_su_t250, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 250, 0.36).
narrative_ontology:measurement(hono_su_t300, honor_satisfaction_mechanism__contraction_reading, suppression_requirement, 300, 0.14).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_mechanism__contraction_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__contraction_reading, honor_satisfaction_mechanism__decline_reading).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__contraction_reading, honor_satisfaction_mechanism__composite_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the honor_satisfaction_mechanism kernel. decline_reading and composite_reading instantiate the same kernel with different structural accounts of the cessation: attrition to fringe status, and a multi-mechanism aggregate respectively. The stories are linked as a constraint family rather than merged, because each reading carries a different epsilon for the same standing arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
