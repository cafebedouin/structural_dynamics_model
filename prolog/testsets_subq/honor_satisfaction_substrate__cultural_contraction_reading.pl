% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_substrate__cultural_contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_satisfaction_substrate__cultural_contraction_reading, []).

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
 *   constraint_id: honor_satisfaction_substrate__cultural_contraction_reading
 *   human_readable: Honor Satisfaction Substrate (Dueling of Honor)
 *   domain: historical_sociology/cultural_anthropology/legal_history
 *
 * SUMMARY:
 *   The honor satisfaction substrate is the institution by which an insult is
 *   answered in the person of the insulted party, up to and including the
 *   duel. The interval runs from 1650 (t=0) to 1950 (t=300). This constraint
 *   is the cultural_contraction_reading of the kernel
 *   honor_satisfaction_substrate: the change is located in the
 *   meaning-structure of honor itself. Under an honor regime a man's worth is
 *   what others recognize it to be, so an unanswered affront literally
 *   subtracts standing, and the duel is the proof procedure that restores it.
 *   Under a dignity regime worth is intrinsic to the person and cannot be
 *   lost by insult, so the duel stops being an available action rather than a
 *   forbidden one. The reading does not deny that legislatures banned
 *   duelling; it denies that the bans did the work. Its evidence is the
 *   pattern of disappearance: in Britain duelling effectively ended in the
 *   1850s with almost no successful prosecutions, while in Germany it
 *   persisted for sixty years after a statutory prohibition and ended only
 *   after 1918, when the officer corps's honor world collapsed. Where the
 *   substrate contracted, the practice vanished without enforcement; where
 *   the substrate held, enforcement was irrelevant. The vocabulary shift from
 *   Ehre to Wuerde, and from honneur to dignite, is the reading's primary
 *   trace.
 *
 * KEY AGENTS:
 *   - hereditary_aristocracy: primary collector (powerful/constrained) - the estate whose standing the code renews
 *   - duel_bound_officer_corps: primary bearer (powerful/identity_locked) - the men who must answer challenges
 *   - dueling_households: secondary bearer (moderate/constrained) - families who absorb the losses without standing to refuse
 *   - honor_tribunals: administrator (institutional/constrained) - adjudicates satisfaction and loses authority as the code contracts
 *   - sovereign_courts: rival administrator (institutional/constrained) - prosecutes unevenly, then absorbs the dispute function
 *   - commercial_professional_class: excluded (organized/mobile) - carries the dignity vocabulary
 *   - peace_church_and_moralists: excluded (organized/mobile) - three centuries of condemnation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_substrate__cultural_contraction_reading, 0.12).
domain_priors:suppression_score(honor_satisfaction_substrate__cultural_contraction_reading, 0.15).
domain_priors:theater_ratio(honor_satisfaction_substrate__cultural_contraction_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__cultural_contraction_reading, extractiveness, 0.12).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__cultural_contraction_reading, accessibility_collapse, 0.22).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__cultural_contraction_reading, resistance, 0.18).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_substrate__cultural_contraction_reading, tangled_rope).
narrative_ontology:human_readable(honor_satisfaction_substrate__cultural_contraction_reading, "Honor Satisfaction Substrate (Dueling of Honor)").
narrative_ontology:topic_domain(honor_satisfaction_substrate__cultural_contraction_reading, "historical_sociology/cultural_anthropology/legal_history").

domain_priors:requires_active_enforcement(honor_satisfaction_substrate__cultural_contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_substrate__cultural_contraction_reading, 'a8527339-9db7-4104-9785-cfbd3dc5e872').
narrative_ontology:cs_kernel_codification('a8527339-9db7-4104-9785-cfbd3dc5e872', distributed).
narrative_ontology:cs_authority_grounding('a8527339-9db7-4104-9785-cfbd3dc5e872', practice).
narrative_ontology:cs_interpretation_layer_present('a8527339-9db7-4104-9785-cfbd3dc5e872').
narrative_ontology:cs_reading_relation('a8527339-9db7-4104-9785-cfbd3dc5e872', honor_satisfaction_substrate__practice_decline_reading, coexists_with).
narrative_ontology:cs_reading_relation('a8527339-9db7-4104-9785-cfbd3dc5e872', honor_satisfaction_substrate__composite_overdetermined_reading, influences).
narrative_ontology:cs_axiom('a8527339-9db7-4104-9785-cfbd3dc5e872', foundational, moral_worth_prior_to_social_estimate).
narrative_ontology:cs_axiom_status(moral_worth_prior_to_social_estimate, holdable).
narrative_ontology:cs_axiom_grounding('a8527339-9db7-4104-9785-cfbd3dc5e872', moral_worth_prior_to_social_estimate, deontological).
narrative_ontology:cs_axiom('a8527339-9db7-4104-9785-cfbd3dc5e872', foundational, honor_satisfaction_restores_standing).
narrative_ontology:cs_axiom_status(honor_satisfaction_restores_standing, overridden).
narrative_ontology:cs_axiom_grounding('a8527339-9db7-4104-9785-cfbd3dc5e872', honor_satisfaction_restores_standing, conventional).
narrative_ontology:cs_reference_frame('a8527339-9db7-4104-9785-cfbd3dc5e872', honor_constitutes_social_standing).
narrative_ontology:cs_drift_state('a8527339-9db7-4104-9785-cfbd3dc5e872', post_dignity_consolidation, gap(axiom_overriding, severe, false)).
narrative_ontology:cs_created_at('a8527339-9db7-4104-9785-cfbd3dc5e872', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_substrate__cultural_contraction_reading, honor_satisfaction_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__cultural_contraction_reading, hereditary_aristocracy).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__cultural_contraction_reading, duel_bound_officer_corps).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__cultural_contraction_reading, dueling_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__cultural_contraction_reading, duel_bound_officer_corps).
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__cultural_contraction_reading, sovereign_courts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Councils of honor attached to regiments and aristocratic assemblies. They decide whether an affront requires satisfaction, set weapons and conditions, and can declare a man unfit to associate with his peers if he declines. They have no police; their rulings are enforced only by the willingness of the honor class to shun those who disobey. Their authority is wholly derivative of the code they interpret, and their jurisdiction narrows as the class that recognizes them shrinks.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, honor_tribunals, agenda_setter,
    institutional, generational, constrained, national).

% Commissioned officers and gentlemen whose standing depends on being seen to answer challenges. A man who refuses loses his regiment, his marriage prospects, and his name; a man who accepts may be killed. They are the ones who stand in the field, and they are also the ones who gain rank and deference from having done so. Their self-conception is fused with the code: leaving it means becoming someone else.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, duel_bound_officer_corps, payer,
    powerful, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_substrate__cultural_contraction_reading, duel_bound_officer_corps, beneficiary).

% The noble estate as a status class. Eligibility to give and receive satisfaction marks who belongs, and the code keeps the boundary against merchants, clergy, and commoners. Individual members bleed for it, but the estate's standing is renewed each time a challenge is answered, and its hold on honor is what the code maintains.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, hereditary_aristocracy, beneficiary,
    powerful, generational, constrained, national).

% Crown courts, marshals, and chancelleries that issue edicts against duelling, grant pardons, and prosecute sporadically. They rely on the same officers the code disciplines, so prosecution is uneven: a duel that kills a popular man brings a trial, a duel inside a regiment brings a reprimand. Over the interval they build defamation and assault jurisdiction that quietly gives insulted men a remedy that does not require a field.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, sovereign_courts, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_substrate__cultural_contraction_reading, sovereign_courts, beneficiary).

% Merchants, lawyers, physicians, journalists, and manufacturers, mostly outside the honor class and often explicitly declared incapable of satisfaction. They cannot challenge or be challenged, and their disputes are handled in commercial courts. Their vocabulary of personal dignity, rights, and conscience offers an account of worth that does not require a field of honor, and it is this vocabulary that eventually becomes the common sense of the society.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, commercial_professional_class, excluded,
    organized, generational, mobile, national).

% Wives, mothers, children, and dependent relatives of men who fight. They bear the funerals, the debts, the widows' portions, and the social consequences of a challenge, and they have no standing to refuse one on a husband's or son's behalf. A duelist's widow inherits the honor of the family together with the loss that pays for it.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, dueling_households, payer,
    moderate, biographical, constrained, regional).

% Clergy, Quakers, and moralist publicists who have condemned duelling for three centuries. Bishops threaten excommunication and penitence; the honor class treats their objections as the opinions of men who cannot understand honor. Their arguments supply the vocabulary later used by legislators and by the commercial class, but they are never admitted to the tribunal that actually decides satisfaction.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__cultural_contraction_reading, peace_church_and_moralists, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_substrate__cultural_contraction_reading, hereditary_aristocracy).
narrative_ontology:fixing_cost_class(honor_satisfaction_substrate__cultural_contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: In a society with no professional police, no central court of appeal, and no credit registries, the honor code settles disputes among armed near-equals and makes reputation usable as collateral: a man who answers a challenge is a man whose word holds, and a man who does not is not. It also coordinates who belongs to the elite and supplies armies with officers who will stand in the line.
% TRANSFER_FUNCTION: It moves deference and credit-worthiness toward those who satisfy claims, and moves mortal risk onto the youngest and least propertied members of the honor class. Households absorb the loss without standing to refuse it, and the excluded commercial class pays the code's boundary costs as social inferiority.
% ABSENT_VOICES: The commercial and professional men declared incapable of satisfaction, the women who are the occasion of many challenges and can never answer one, and the clergy who condemn the practice. Their exclusion is what keeps the code's account of honor coherent, and the dignity culture is carried by exactly these seats.
% DISAPPEARANCE_RATIONALE: The code is load-bearing where it operates: aristocratic credit, officer discipline, marriage markets, libel, and the boundary of elite status all run through it. In 1700 its overnight disappearance would have left no substitute for reputation-backed credit or for insult settlement among armed men; by 1950 the same disappearance is nearly uneventful because courts, commercial credit, and the dignity vocabulary have already taken over its work. That asymmetry is the reading's point: the substrate contracted as the substitutes grew.
% FOUNDING_PROBLEM: How does a dispersed elite without police or central courts make reputation reliable and settle disputes of insult without descending into feuds among men who are always armed?
% FOUNDING_PROBLEM_CORROBORATION: The honor tribunals attest the problem is perennial, since they kept jurisdiction into the twentieth century. Outside the honor class, legal historians, sociologists of the honor-to-dignity shift, and the commercial class's own petitions attest the problem was absorbed by state courts, defamation law, and commercial credit and that what remains is ceremonial. No member of the dueling class attests that the code still solves a problem that cannot be solved otherwise.
narrative_ontology:disappearance_verdict(honor_satisfaction_substrate__cultural_contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_satisfaction_substrate__cultural_contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_substrate__cultural_contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_substrate__cultural_contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_substrate__cultural_contraction_reading, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_substrate__cultural_contraction_reading_tests).
:- end_tests(honor_satisfaction_substrate__cultural_contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are scored for the standing arrangement under contest, from this reading's own lights, and base_properties record the terminal point of the interval (t=300), matching the last row of the measurement series. That convention matters here: the terminal substrate is a residue (extractiveness 0.12, suppression 0.15, theater 0.55), while the operative substrate at mid-interval was still lethal (extractiveness 0.62-0.66, suppression 0.62-0.66 at t=150-200). Read alone, the base numbers make the code look inert; the series is the record of how it got there. Theater rises monotonically from 0.10 to 0.55 because the ritual apparatus (tribunals, seconds, code commentaries, ceremonial satisfaction) outlived the function it served: later duels were increasingly staged for satisfaction without intent to kill, and tribunals spent more time on procedure than on outcomes. Suppression falls from 0.70 to 0.15 as the code's grip on its own members loosened: the same tribunals that once compelled a man to the field ended by negotiating apologies. Extractiveness falls from 0.75 to 0.12, the residual being the surviving honor cultures (military honor, family honor violence, reputation sanctions) that the dignity order has not reached. Accessibility collapse and resistance are scored at the terminal point: alternatives are now wide (0.22) and active resistance to the dignity order is marginal (0.18). All three tracked metrics are authored on one shared grid [0, 50, 100, 150, 200, 250, 300] so no metric is sampled where another is not. The coordination type is identity_coordination: the code's primary work is boundary maintenance and standing, with the duelling apparatus as its enforcement arm, and the complexity offset of that type does not excuse the asymmetric costs documented above.
 *
 * PERSPECTIVAL GAP:
 *   Seats at the same nominal power level compute differently, and that is the story. hereditary_aristocracy and duel_bound_officer_corps are both 'powerful', but the estate collects standing while the officers pay with their bodies; the differentiating structural facts are the beneficiary/victim declarations and the officers' identity_locked exit. From the officer's seat the code is a necessity that consumes him; from the estate's seat the same code is a boundary that renews itself each time one of its members is consumed. honor_tribunals and sovereign_courts are both 'institutional' agenda-setters, but the tribunals' authority is entirely derived from the code and shrinks with it, while the courts' authority grows as they absorb the dispute function. The commercial_professional_class is organized and excluded: from its seat the code is not a burden but a closed door, and the dignity vocabulary is an asset rather than a threat. The households are moderate and constrained: they bear the loss and cannot refuse the challenge that causes it. The moralists are organized and excluded: their condemnation is three centuries old and becomes effective only once the substrate has already moved.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries: hereditary_aristocracy, the estate whose boundary and standing the code maintains, sitting near the beneficiary end. Declared victims: duel_bound_officer_corps, the men who must fight, whose identity_locked exit pushes them near the full-target end even though they gain status; and dueling_households, who bear the loss without agency, whose constrained exit also pushes them toward the target end. honor_tribunals and sovereign_courts sit at the agenda-setting end: the tribunals toward the beneficiary side because their authority is a function of the code's persistence, the courts nearer the middle because they are simultaneously the code's beneficiary (relying on honor for officer discipline) and its rival (building the defamation jurisdiction that replaces it), with secondary_role beneficiary recording the first relation. The commercial class and the moralists sit nearest the beneficiary end of the eventual dignity order and the target end of the honor order: exclusion from standing is a cost, but their mobile exits run into legal and commercial institutions that do not require honor. No directionality override is declared: the beneficiary/victim declarations plus exit options already separate the seats, and the two 'powerful' seats separate on the victim declaration rather than on power.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's job is to keep two misreadings apart. The first is pure extraction: if the code were a racket run by tribunals for fees, its disappearance would be a simple matter of enforcement. But the code really did solve a coordination problem (reputation assurance, dispute settlement, officer supply) and its participants mostly believed in it, which is why only an endogenous transformation was durable. The second is pure coordination: if the code were only a reputation standard, the deaths, the coercion of young men, and the exclusion of women and merchants would be invisible. The tangled reading holds both: coordination and extraction rode in the same structure, and the contraction removed both at once. The residual after 1920 is mandatrophic in the narrow sense: tribunals, titles, and ceremonial satisfaction persist while the problem they were built for is handled elsewhere. The code is not resolved by having been defeated but by having been replaced, and the replacement carries its own costs, since the dignity order polices reputation through defamation law and rights litigation. The receipt surface records the capture half honestly: the estate is the seat to which the code's product demonstrably accrued, and the cost of removing the code by enforcement, for the seat that could enforce (the crown), was prohibitive for most of the interval, which is exactly why this reading locates the change in the substrate rather than in a successful fix.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    substrate_erosion_or_supersession,
    'Is the honor substrate a natural feature of the social order whose supporting conditions eroded, or a constructed coordination-and-extraction structure whose function was superseded by other institutions?',
    'Compare cases where the practice disappeared without a functional substitute (rapid state collapse, colonial imposition) against cases where substitutes preceded the contraction (England, the Netherlands). If the practice vanishes only after substitutes exist, supersession is the better account; if it vanishes together with its conditions, erosion is.',
    'Under erosion, the contraction is a natural cultural change with no accountable party and the code''s costs are like weather. Under supersession, the transformation is a political redistribution: the state and the commercial class gained jurisdiction that the honor class lost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(substrate_erosion_or_supersession, conceptual, 'Whether the contraction is substrate erosion or institutional supersession.').

omega_variable(
    reading_disagreement_locus,
    'This constraint is one reading (cultural_contraction) of kernel honor_satisfaction_substrate. Where is the disagreement with the sibling readings located: in the persistence of the honor code''s normative substrate, in the causal weight of legal enforcement, or in the independence of the two pathways?',
    'Locate the differences structurally. The practice_decline reading keeps the substrate constant and raises the weight of exogenous enforcement; the composite reading keeps both pathways but treats them as non-independent. Separating evidence: regions and decades where legal prohibition was strong but duels persisted (Germany before 1914), or where enforcement was weak but duels vanished (Britain after 1850).',
    'If enforcement did the work, the honor code''s own transformation is derivative and this reading overstates endogenous change. If the meaning-change did the work, legal prohibition is a symptom and the composite reading''s weighting is wrong.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'Where the sibling readings of the kernel structurally disagree.').

omega_variable(
    dignity_regime_replacement,
    'Did the dignity order remove the constraint, or replace it with another regime that carries its own suppression (rights, legal personality, court-adjudicated reputation)?',
    'Examine the new burden-bearers under the dignity order: those without standing to litigate (the poor, the legally incapacitated, colonial subjects), and the ways defamation law and the criminal code continue to police insult.',
    'If dignity is a replacement rather than a removal, the contraction redistributes rather than reduces the coercion of reputation, and the net cost of the post-duel order needs its own measurement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dignity_regime_replacement, conceptual, 'Whether dignity removed or replaced the honor constraint.').

omega_variable(
    duel_mortality_estimate,
    'How many deaths and injuries did the honor code actually cause, and how lethal were duels in practice?',
    'Regimental records, coroners'' returns, and press reports of duels, comparing pistol duels (lower lethality, more deloping) with sabre duels.',
    'Low mortality would weaken the extraction account and make the code look mostly like a status-coordination device; high mortality would strengthen it and raise the base extractiveness of the operative period.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(duel_mortality_estimate, empirical, 'The actual mortality of duelling.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_substrate__cultural_contraction_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(hono_tr_t50, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 50, 0.12).
narrative_ontology:measurement(hono_tr_t100, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 100, 0.18).
narrative_ontology:measurement(hono_tr_t150, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 150, 0.25).
narrative_ontology:measurement(hono_tr_t200, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 200, 0.35).
narrative_ontology:measurement(hono_tr_t250, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 250, 0.48).
narrative_ontology:measurement(hono_tr_t300, honor_satisfaction_substrate__cultural_contraction_reading, theater_ratio, 300, 0.55).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 0, 0.75).
narrative_ontology:measurement(hono_be_t50, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 50, 0.72).
narrative_ontology:measurement(hono_be_t100, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 100, 0.68).
narrative_ontology:measurement(hono_be_t150, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 150, 0.66).
narrative_ontology:measurement(hono_be_t200, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 200, 0.62).
narrative_ontology:measurement(hono_be_t250, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 250, 0.45).
narrative_ontology:measurement(hono_be_t300, honor_satisfaction_substrate__cultural_contraction_reading, base_extractiveness, 300, 0.12).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(hono_su_t50, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement(hono_su_t100, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 100, 0.68).
narrative_ontology:measurement(hono_su_t150, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 150, 0.66).
narrative_ontology:measurement(hono_su_t200, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 200, 0.62).
narrative_ontology:measurement(hono_su_t250, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 250, 0.42).
narrative_ontology:measurement(hono_su_t300, honor_satisfaction_substrate__cultural_contraction_reading, suppression_requirement, 300, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_substrate__cultural_contraction_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__cultural_contraction_reading, honor_satisfaction_substrate__practice_decline_reading).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__cultural_contraction_reading, honor_satisfaction_substrate__composite_overdetermined_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the kernel honor_satisfaction_substrate. This story (cultural_contraction_reading) holds that the normative substrate itself was replaced, from honor's worth-by-recognition to dignity's worth-by-personhood. The practice_decline_reading is a rival on the same kernel: it keeps the substrate and shifts the causal weight to exogenous enforcement. The composite_overdetermined_reading is downstream of both: it accepts the endogenous pathway this reading documents and the exogenous pathway the decline reading documents, but denies that they are independent. The epsilon values differ across the family because the readings assign different extraction to the operative period: this reading scores the code's own coercion high and the state's enforcement low, while the decline reading reverses that emphasis.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
