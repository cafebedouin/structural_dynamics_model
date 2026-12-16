% ============================================================================
% CONSTRAINT STORY: honor_violence_legitimacy__composite_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_honor_violence_legitimacy__composite_reading, []).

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
 *   constraint_id: honor_violence_legitimacy__composite_reading
 *   human_readable: Honor-Code Duel Enforcement under Composite Decline (External Costs + Honor Redefinition)
 *   domain: historical/sociological/legal-anthropological
 *
 * SUMMARY:
 *   This constraint is one reading of the honor_violence_legitimacy kernel:
 *   the standing arrangement in which a gentleman's or officer's honor was
 *   adjudicated by the duel, 1780-1910. The composite reading holds that two
 *   mechanisms operated at once and interacted. The drop mechanism is
 *   external cost pressure: criminal statutes, military regulation, civil
 *   litigation, insurance and career costs, and the expense of an
 *   aristocratic code in a commercial economy. The contraction mechanism is
 *   conceptual redefinition: honor itself was re-described as moral
 *   character, credit-worthiness, Christian gentility, and domestic
 *   respectability, so that violence became not merely costly but
 *   dishonorable. The composite reading's distinctive claim is that these are
 *   not additive alternatives: the contraction edge is what made the drop
 *   mechanism insufficient alone. Rising costs without redefinition produce a
 *   code that remains legitimate but rare (duels become discreet, litigated,
 *   socially expensive); redefinition without cost pressure produces a code
 *   that is denounced but still practiced where status depends on it. Only
 *   together do they produce the observed pattern: duels becoming rare, the
 *   honor apparatus becoming more elaborate, and extraction being re-routed
 *   onto new victims rather than ending. The reading also predicts different
 *   victim sets for the two mechanisms: the drop mechanism's victims are the
 *   duelists and their households, who bear mortal and legal risk; the
 *   contraction mechanism's victims are those conscripted into the new moral
 *   honor (women, servants, the working classes) and those whose identity was
 *   vested in the old code and lost standing when it was redefined. The
 *   claimed type (tangled_rope) reflects the standing arrangement's
 *   structure: a genuine reputation-adjudication function and an asymmetric
 *   extraction enforced through honor courts and social death. The metrics
 *   are authored independently of that claim, describe the interval's end
 *   state, and the measurement series carry the trajectory.
 *
 * KEY AGENTS:
 *   - - aristocratic_officer_corps: Primary administrator and status beneficiary (organized/constrained) - sets the code and staffs the honor courts, and its standing rides on the code's authority
 *   - - challenged_officers: Primary target (moderate/identity_locked) - bear mortal risk, legal jeopardy, and career compulsion
 *   - - duelists_widows_and_children: Secondary target (powerless/trapped) - inherit the household consequences without standing in the honor courts
 *   - - common_soldiers_and_servants: Secondary target (powerless/trapped) - bound by honor discipline without access to satisfaction
 *   - - gentry_women: Secondary target and later carrier of the redefinition (moderate/constrained) - adjudicated by the code, excluded from satisfaction, eventually its moral redefiners
 *   - - military_command_hierarchy: Institutional beneficiary and overseer (institutional/constrained) - relies on honor discipline while formally prohibiting duels
 *   - - commercial_professional_class: Beneficiary of the contraction edge (organized/mobile) - outside the dueling order, captures the authority to define honor
 *   - - state_criminal_authorities: Cost-setter (institutional/constrained) - legislates and prosecutes, unevenly and in dependence on the honor-bound classes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_violence_legitimacy__composite_reading, 0.44).
domain_priors:suppression_score(honor_violence_legitimacy__composite_reading, 0.64).
domain_priors:theater_ratio(honor_violence_legitimacy__composite_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__composite_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(honor_violence_legitimacy__composite_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(honor_violence_legitimacy__composite_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__composite_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(honor_violence_legitimacy__composite_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_violence_legitimacy__composite_reading, tangled_rope).
narrative_ontology:human_readable(honor_violence_legitimacy__composite_reading, "Honor-Code Duel Enforcement under Composite Decline (External Costs + Honor Redefinition)").
narrative_ontology:topic_domain(honor_violence_legitimacy__composite_reading, "historical/sociological/legal-anthropological").

domain_priors:requires_active_enforcement(honor_violence_legitimacy__composite_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_violence_legitimacy__composite_reading, '4ff7514b-9510-43a4-8f44-4b56597d5889').
narrative_ontology:cs_kernel_codification('4ff7514b-9510-43a4-8f44-4b56597d5889', distributed).
narrative_ontology:cs_authority_grounding('4ff7514b-9510-43a4-8f44-4b56597d5889', practice).
narrative_ontology:cs_interpretation_layer_present('4ff7514b-9510-43a4-8f44-4b56597d5889').
narrative_ontology:cs_reading_relation('4ff7514b-9510-43a4-8f44-4b56597d5889', honor_violence_legitimacy__drop_reading, influences).
narrative_ontology:cs_reading_relation('4ff7514b-9510-43a4-8f44-4b56597d5889', honor_violence_legitimacy__contraction_reading, coexists_with).
narrative_ontology:cs_axiom('4ff7514b-9510-43a4-8f44-4b56597d5889', foundational, legitimacy_redefinition_co_occurred_with_cost_pressure).
narrative_ontology:cs_axiom_status(legitimacy_redefinition_co_occurred_with_cost_pressure, holdable).
narrative_ontology:cs_axiom_grounding('4ff7514b-9510-43a4-8f44-4b56597d5889', legitimacy_redefinition_co_occurred_with_cost_pressure, empirically_contingent).
narrative_ontology:cs_axiom('4ff7514b-9510-43a4-8f44-4b56597d5889', secondary, neither_mechanism_alone_explains_decline).
narrative_ontology:cs_axiom_status(neither_mechanism_alone_explains_decline, holdable).
narrative_ontology:cs_axiom_grounding('4ff7514b-9510-43a4-8f44-4b56597d5889', neither_mechanism_alone_explains_decline, empirically_contingent).
narrative_ontology:cs_reference_frame('4ff7514b-9510-43a4-8f44-4b56597d5889', martial_honor_identity_regime).
narrative_ontology:cs_drift_state('4ff7514b-9510-43a4-8f44-4b56597d5889', long_nineteenth_century_close, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('4ff7514b-9510-43a4-8f44-4b56597d5889', '').
narrative_ontology:cs_kernel_id(honor_violence_legitimacy__composite_reading, honor_violence_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__composite_reading, aristocratic_officer_corps).
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__composite_reading, military_command_hierarchy).
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__composite_reading, commercial_professional_class).
narrative_ontology:constraint_victim(honor_violence_legitimacy__composite_reading, challenged_officers).
narrative_ontology:constraint_victim(honor_violence_legitimacy__composite_reading, duelists_widows_and_children).
narrative_ontology:constraint_victim(honor_violence_legitimacy__composite_reading, common_soldiers_and_servants).
narrative_ontology:constraint_victim(honor_violence_legitimacy__composite_reading, gentry_women).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The body of noble and gentleman officers that staffs the courts of honor, the seconds' negotiations, and the informal judgments deciding who must fight and who may apologize. Its elders interpret the code and its members' standing depends on the code's authority, which also gives the corps leverage against civilian law and the state. An officer who refuses the code risks social death; the corps collectively loses its distinctive status if the code loses legitimacy.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, aristocratic_officer_corps, agenda_setter,
    organized, generational, constrained, national).

% The officers named in a public insult or a regimental affair who must choose between a challenge and the loss of their standing. They bear the exchange of fire, the risk of death or maiming, legal jeopardy, and the career consequences of refusal. Their professional identity is fused with the code, so accepting the risk is how they remain who they are; a satisfied challenge can also make an officer's reputation, which is why the code is not only a burden to them.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, challenged_officers, payer,
    moderate, biographical, identity_locked, national).

% The households of men who fought. They inherit the financial and social consequences of a death or a wound, have no standing in the courts of honor that decided the matter, and in a society where a widow's status depends on her husband's honor they cannot litigate the decision that ended their livelihood. Duels becoming rarer changes little for them: each remaining duel still carries the full cost.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, duelists_widows_and_children, payer,
    powerless, generational, trapped, local).

% The command structure above the officer corps, which relies on honor to make officers dependable without paying for a larger military police apparatus. It officially prohibits duels and can punish them, but it also depends on the honor courts it is supposed to oversee; when the code contracts, command loses a disciplinary tool and gains a personnel problem. Its authority over officers is shared with a code it does not author.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, military_command_hierarchy, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(honor_violence_legitimacy__composite_reading, military_command_hierarchy, agenda_setter).

% Merchants, bankers, lawyers, and publishers whose standing rests on credit, contract, and character rather than martial courage. They are outside the dueling order and cannot demand satisfaction, but their vocabulary of honor steadily captures the definition of a respectable man; as the code contracts they inherit the authority to define honor without ever having paid its mortal costs. Their alternatives are real: they can live, marry, and be trusted within a commercial order that does not require them to fight.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, commercial_professional_class, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(honor_violence_legitimacy__composite_reading, commercial_professional_class, excluded).

% Women of the property-owning and officer families whose reputations, marriages, and households are adjudicated by a code they cannot invoke for satisfaction. They carry the double standard (a man's insult can be settled by a duel; a woman's reputation admits no equivalent act), the widowhood risk, and the labor of sustaining the family's honor. By the later period many become the most articulate carriers of a redefined honor, gaining moral authority in exchange for new domestic obligations.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, gentry_women, payer,
    moderate, biographical, constrained, national).

% Soldiers and servants whose obedience is enforced by flogging, dismissal, and dependency while their officers settle slights with pistols. They bear the honor system's hierarchy without access to its satisfaction: their honor is their masters', and a household's or regiment's honor disputes fall on them as labor, risk, and punishment. They have no court, no seconds, and no exit except desertion or destitution.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, common_soldiers_and_servants, payer,
    powerless, biographical, trapped, local).

% Prosecutors, judges, and legislators who criminalize the duel and set its legal cost. Their statutes are real but unevenly enforced: juries of property-owning men acquit, courts impose light sentences, and military tribunals shield officers, so their authority over the code is shared with the institution they prosecute. They could raise costs sharply, but they depend on the honor-bound classes for the state's legitimacy and for its officer corps.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__composite_reading, state_criminal_authorities, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_violence_legitimacy__composite_reading, aristocratic_officer_corps).
narrative_ontology:fixing_cost_class(honor_violence_legitimacy__composite_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates reputation where formal law and credit institutions cannot cheaply verify a man's reliability: the duel and the courts of honor supply a costly, public settlement of insults and a shared standard for who may be trusted, married, commanded, or credited. It also coordinates the officer corps's internal discipline, giving command a means of assessing dependability without a larger military police apparatus.
% TRANSFER_FUNCTION: Moves status, deference, marriageability, and credit access toward those who satisfy the code, and moves mortal risk, legal jeopardy, and household insecurity onto challengers, seconds, and their dependents. In the contraction phase it transfers the authority to define honor from the officer corps to the commercial-professional class, without transferring the costs that the old definition imposed.
% ABSENT_VOICES: Those who would object but are not in the honor courts: the widows and children of duelists, who bear the outcome but cannot appeal it; servants and common soldiers, whose honor is their masters' and whose disputes are settled by discipline rather than satisfaction; women, whose reputations are adjudicated without any equivalent right to demand satisfaction; and the working-class men whose own violent honor disputes fall outside the aristocratic code. The commercial-professional class is the exception: excluded early, it becomes the loudest voice by the end, which is itself part of the composite reading's claim.
% DISAPPEARANCE_RATIONALE: If the honor code and its duel enforcement vanished in 1780, officer discipline, credit reputations, marriage markets, and the settlement of insults would have reorganized around the state's courts and commercial information. By 1910 the rearrangement would be smaller because the contraction had already moved much of honor's function into credit and character, but the officer corps's personnel system and the gendered reputational economy would still visibly rearrange.
% FOUNDING_PROBLEM: In aristocratic society a man's credit, command authority, and marriageability rested on reputation that no cheap formal institution could verify; the honor code and the duel supplied a costly public proof of reliability and a settlement for insults where courts were slow, inaccessible, or unwilling to adjudicate matters of status.
% FOUNDING_PROBLEM_CORROBORATION: The officer corps and its honor courts attest the problem as still live from inside the beneficiary set. Outside that set, commercial credit records and jurists attest that reputation was verifiable by other means by mid-century, and legal-anthropological scholarship reconstructs the original dispute-settlement function from court records; widows' petitions and servants' testimony attest the costs the code's own account omits. No party outside the officer corps attests that the martial version of the problem remained live in 1910.
narrative_ontology:disappearance_verdict(honor_violence_legitimacy__composite_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_violence_legitimacy__composite_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_violence_legitimacy__composite_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_violence_legitimacy__composite_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_violence_legitimacy__composite_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_violence_legitimacy__composite_reading_tests).
:- end_tests(honor_violence_legitimacy__composite_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high through the first half of the interval: the code compels officers to risk death or maiming for slights, and it governs the households, servants, and women who cannot invoke it. It declines thereafter, but the composite reading predicts a floor rather than a fall to zero, because the contraction re-routes extraction into reputational and gendered forms while the drop mechanism reduces the frequency of the duel itself. The authored series shows that floor: base_extractiveness falls from 0.70 to 0.44 while the duel's actual frequency falls much faster. Theater_ratio rises monotonically from 0.12 to 0.55: the honor courts, codes, and Ehrenraete become more elaborate exactly as the practice they administer becomes rarer, the classic substitution of proxy activity for function. Suppression_requirement is authored as a hump (0.68 to 0.82 to 0.64) because enforcement effort rose through mid-century (statutory bans, military courts, formal codes) before the redefinition made the code less able to command identity; the base suppression is the interval-end value. Accessibility_collapse (0.38 at the end) and resistance (0.62) are authored for the end state: alternatives to violent honor were widely available and actively advocated, while the officer corps and traditionalists still resisted. All three time series share a single seven-point grid so no metric is sampled on a different clock.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the officer corps's seat the code is a functioning coordination it administers at some cost to itself. From the challenged officer's seat the same code is a trap that converts an insult into mortal risk with no honorable exit. From the widow's seat it is a transfer of her household's future to a status economy she cannot litigate. From the commercial class's seat it is an obsolete aristocracy whose reputation function is already better performed by credit and contract, and whose redefinition hands them authority they never paid for in blood. From the common soldier's seat it is a hierarchy that punishes him for the same slights his officer settles with pistols. The engine computes per-seat types from the declared power and exit positions; these divergences are structural, not rhetorical.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end (d low): the officer corps administers and holds status; military command relies on honor discipline; the commercial-professional class captures the redefinition's authority. Victims sit toward the target end (d high): challenged officers are identity-locked into the code and bear its risk; widows and children are trapped and powerless; common soldiers and servants are trapped without satisfaction; gentry women are constrained, adjudicated but not satisfiable. The commercial class's mobile exit keeps it nearest the beneficiary end, while the challenged officer's identity lock keeps him nearest the target end despite the status he can win. No directionality overrides are authored: the beneficiary and victim declarations plus exit options already separate the seats, and an override keyed to a power atom would blur agents the derivation distinguishes by exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is exactly what distinguishes this reading from its siblings. If only the drop mechanism is seen, the code looks like a rational institution responding to costs: fewer duels, less extraction, a normal decline. If only the contraction is seen, the code looks like a rope dissolving into a better-defined honor. The composite reading says the mandate (reputation verification) was taken over by other institutions (commercial credit, state courts, professional police) while the code's apparatus persisted and its extraction was re-routed. That makes the end state piton-like (elaborate codes, rare duels, theatrical maintenance) without conceding that it is merely inertial: the commercial class is actively using the redefined honor, and the officer corps is actively defending its remnant. The composite prevents two mislabels: calling the decline a pure cost-response (drop) when legitimacy was being redefined, and calling the redefinition pure liberation (contraction) when it conscripted new victims.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    composite_mechanism_interaction,
    'Were external cost pressure and honor redefinition independent causes, or did each depend on the other (contraction enabling the drop mechanism, or costs making the redefinition available)?',
    'Comparative timing across jurisdictions: whether honor redefinition gained traction before legal and economic costs rose, and whether dueling persisted where costs rose without redefinition. Within-case process tracing of honor-court records and reformist pamphlets against prosecution and probate records.',
    'If redefinition occurred without prior cost pressure, contraction alone explains and the composite collapses into contraction; if duels persisted under high costs without redefinition, drop alone is insufficient and the composite is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(composite_mechanism_interaction, empirical, 'Interaction structure between the cost-pressure and redefinition mechanisms in this reading of honor_violence_legitimacy; siblings differ (drop_reading treats costs as sufficient, contraction_reading treats redefinition as sufficient).').

omega_variable(
    kernel_disagreement_location,
    'Where is the disagreement among the kernel''s readings located: in the content of honor, in its practical enforcement, or in the causal weight assigned to each?',
    'Read the period''s actors: honor-court records and dueling-code commentaries record whether honor''s content was treated as fixed or redefined; police, court, and financial records record cost pressure; compare the explanatory weight each reading must assign.',
    'If the actors themselves redefined honor, the contraction edge is real and the drop reading''s premise that legitimacy remained is false; if they treated honor as fixed while costs rose, the drop reading gains. Locating the disagreement determines whether the three readings are rival causal claims or different levels of one process.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, conceptual, 'Location of the kernel contest across the three readings of honor_violence_legitimacy.').

omega_variable(
    victim_set_under_redefinition,
    'Does the contraction mechanism''s moralized honor reduce extraction overall, or re-route it onto new victims (women, servants, the working class)?',
    'Compare extraction profiles of the old and new honor regimes: duel mortality and widowhood against reputational policing, gendered domesticity, respectability costs, and the disciplinary regimes of bourgeois morality.',
    'If re-routing dominates, the post-redefinition arrangement is itself a tangled rope and the composite should not be read as a decline in extraction; if it genuinely reduces, the contraction is a rope-forming transition and the composite is a partial liberation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_under_redefinition, conceptual, 'Whether the redefinition lowers or re-routes the extraction profile.').

omega_variable(
    legal_cost_effectiveness,
    'Did legal prohibition impose real costs on duelists, or function as ritual cover (jury acquittals, light sentences, military tribunals shielding officers)?',
    'Conviction rates, sentences, career consequences, and the acquittal behavior of property-owning juries across jurisdictions.',
    'If prosecution was largely theatrical, the drop mechanism''s cost pressure is weaker than the drop reading claims and the composite leans toward the contraction; if prosecutions bit, the cost mechanism is real and the composite''s interaction claim is better supported.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(legal_cost_effectiveness, empirical, 'Effectiveness of the state''s legal cost imposition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_violence_legitimacy__composite_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_violence_legitimacy__composite_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(hono_tr_t20, honor_violence_legitimacy__composite_reading, theater_ratio, 20, 0.15).
narrative_ontology:measurement(hono_tr_t40, honor_violence_legitimacy__composite_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(hono_tr_t60, honor_violence_legitimacy__composite_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(hono_tr_t80, honor_violence_legitimacy__composite_reading, theater_ratio, 80, 0.36).
narrative_ontology:measurement(hono_tr_t100, honor_violence_legitimacy__composite_reading, theater_ratio, 100, 0.47).
narrative_ontology:measurement(hono_tr_t130, honor_violence_legitimacy__composite_reading, theater_ratio, 130, 0.55).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_violence_legitimacy__composite_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(hono_be_t20, honor_violence_legitimacy__composite_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(hono_be_t40, honor_violence_legitimacy__composite_reading, base_extractiveness, 40, 0.64).
narrative_ontology:measurement(hono_be_t60, honor_violence_legitimacy__composite_reading, base_extractiveness, 60, 0.6).
narrative_ontology:measurement(hono_be_t80, honor_violence_legitimacy__composite_reading, base_extractiveness, 80, 0.54).
narrative_ontology:measurement(hono_be_t100, honor_violence_legitimacy__composite_reading, base_extractiveness, 100, 0.5).
narrative_ontology:measurement(hono_be_t130, honor_violence_legitimacy__composite_reading, base_extractiveness, 130, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_violence_legitimacy__composite_reading, suppression_requirement, 0, 0.68).
narrative_ontology:measurement(hono_su_t20, honor_violence_legitimacy__composite_reading, suppression_requirement, 20, 0.72).
narrative_ontology:measurement(hono_su_t40, honor_violence_legitimacy__composite_reading, suppression_requirement, 40, 0.78).
narrative_ontology:measurement(hono_su_t60, honor_violence_legitimacy__composite_reading, suppression_requirement, 60, 0.82).
narrative_ontology:measurement(hono_su_t80, honor_violence_legitimacy__composite_reading, suppression_requirement, 80, 0.8).
narrative_ontology:measurement(hono_su_t100, honor_violence_legitimacy__composite_reading, suppression_requirement, 100, 0.74).
narrative_ontology:measurement(hono_su_t130, honor_violence_legitimacy__composite_reading, suppression_requirement, 130, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_violence_legitimacy__composite_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_violence_legitimacy__composite_reading, honor_violence_legitimacy__drop_reading).
narrative_ontology:affects_constraint(honor_violence_legitimacy__composite_reading, honor_violence_legitimacy__contraction_reading).

% DUAL FORMULATION NOTE:
% One kernel, three constraints: the honor_violence_legitimacy family decomposes by where each reading locates the change. drop_reading locates it in the cost environment (honor's content fixed, practice rare); contraction_reading locates it in honor's content (practice follows the redefinition); composite_reading locates it in their interaction (each mechanism changes the conditions under which the other operates). The readings share the standing arrangement as referent but have different extractiveness profiles: drop predicts extraction falls with duel frequency; contraction predicts extraction is re-routed rather than reduced; composite predicts an extraction floor and a rising theater ratio. The sibling IDs are linked by convention (double-underscore family naming); each member should link back to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
