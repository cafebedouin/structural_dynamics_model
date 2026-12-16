% ============================================================================
% CONSTRAINT STORY: marriage_sacrament__civic_pastoral_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_sacrament__civic_pastoral_reading, []).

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
 *   constraint_id: marriage_sacrament__civic_pastoral_reading
 *   human_readable: Pastoral-Discernment Reading of Sacramental Marriage (Civic-Pastoral)
 *   domain: religious/canonical/social
 *
 * SUMMARY:
 *   This story models the civic-pastoral reading of the Catholic marriage
 *   discipline: marriage as a pastoral relationship subject to human failure,
 *   with indissolubility held as an ideal that requires compassionate
 *   discernment in individual cases. It is one reading of the
 *   marriage_sacrament kernel. The sibling hierarchical_indissolubility
 *   reading treats the bond as an ontological reality whose permanence is
 *   constitutive and whose adjudication belongs to the hierarchy; the two
 *   readings share the same texts and sacraments but instantiate different
 *   constraints with different epsilon, different victim sets and different
 *   authority structures. The pastoral reading's practical achievements are
 *   real: it gives pastors and penitents a pathway through failed marriages
 *   and keeps the Church's moral language connected to family life. Its costs
 *   are also real and asymmetric: doctrinal stability functions as the
 *   resource that funds the pathway, and those whose religious identity is
 *   bound to the doctrinal form bear the loss while the authority that spends
 *   it insists nothing has changed. Inconsistent enforcement across dioceses
 *   converts doctrine into a matter of local option, which is why the
 *   constraint's coercive load never disappears but changes target: at the
 *   remarried excluded before the reforms, at traditionalist dissent after
 *   them.
 *
 * KEY AGENTS:
 *   - - divorced_and_remarried_catholics: Primary beneficiary (moderate/constrained) - receives the sacramental pathway, bears process costs
 *   - - traditional_catholics: Primary target (moderate/identity_locked) - bears the doctrinal relativization the pathway consumes
 *   - - diocesan_bishops: Agenda setter (institutional/constrained) - administers discernment and tribunals, unevenly
 *   - - apostolic_see_dicasteries: Agenda setter (institutional/constrained) - defines the pathway and denies that doctrine changed
 *   - - tribunal_officials_and_canonists: Secondary actor (organized/mobile) - administers cases, collects fees and professional standing
 *   - - respondent_spouses: Excluded party (powerless/trapped) - bound by declarations made about their marriage without their voice
 *   - - moral_theologians: Analytical observer (analytical/analytical) - sees both the continuity and the rupture arguments
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_sacrament__civic_pastoral_reading, 0.55).
domain_priors:suppression_score(marriage_sacrament__civic_pastoral_reading, 0.54).
domain_priors:theater_ratio(marriage_sacrament__civic_pastoral_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_sacrament__civic_pastoral_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(marriage_sacrament__civic_pastoral_reading, suppression_requirement, 0.54).
narrative_ontology:constraint_metric(marriage_sacrament__civic_pastoral_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_sacrament__civic_pastoral_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_sacrament__civic_pastoral_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_sacrament__civic_pastoral_reading, tangled_rope).
narrative_ontology:human_readable(marriage_sacrament__civic_pastoral_reading, "Pastoral-Discernment Reading of Sacramental Marriage (Civic-Pastoral)").
narrative_ontology:topic_domain(marriage_sacrament__civic_pastoral_reading, "religious/canonical/social").

domain_priors:requires_active_enforcement(marriage_sacrament__civic_pastoral_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_sacrament__civic_pastoral_reading, 'a658ed91-f61f-469c-b28c-c00fb3976b51').
narrative_ontology:cs_kernel_codification('a658ed91-f61f-469c-b28c-c00fb3976b51', fixed_text).
narrative_ontology:cs_authority_grounding('a658ed91-f61f-469c-b28c-c00fb3976b51', practice).
narrative_ontology:cs_interpretation_layer_present('a658ed91-f61f-469c-b28c-c00fb3976b51').
narrative_ontology:cs_reading_relation('a658ed91-f61f-469c-b28c-c00fb3976b51', marriage_sacrament__hierarchical_indissolubility_reading, influences).
narrative_ontology:cs_axiom('a658ed91-f61f-469c-b28c-c00fb3976b51', foundational, marriage_is_a_human_relationship_subject_to_failure).
narrative_ontology:cs_axiom_status(marriage_is_a_human_relationship_subject_to_failure, holdable).
narrative_ontology:cs_axiom_grounding('a658ed91-f61f-469c-b28c-c00fb3976b51', marriage_is_a_human_relationship_subject_to_failure, empirically_contingent).
narrative_ontology:cs_axiom('a658ed91-f61f-469c-b28c-c00fb3976b51', foundational, informed_conscience_governs_sacramental_access).
narrative_ontology:cs_axiom_status(informed_conscience_governs_sacramental_access, holdable).
narrative_ontology:cs_axiom_grounding('a658ed91-f61f-469c-b28c-c00fb3976b51', informed_conscience_governs_sacramental_access, deontological).
narrative_ontology:cs_reference_frame('a658ed91-f61f-469c-b28c-c00fb3976b51', marriage_as_accompanied_pastoral_relationship).
narrative_ontology:cs_drift_state('a658ed91-f61f-469c-b28c-c00fb3976b51', contemporary_synodal_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('a658ed91-f61f-469c-b28c-c00fb3976b51', '').
narrative_ontology:cs_kernel_id(marriage_sacrament__civic_pastoral_reading, marriage_sacrament).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_sacrament__civic_pastoral_reading, divorced_and_remarried_catholics).
narrative_ontology:constraint_victim(marriage_sacrament__civic_pastoral_reading, traditional_catholics).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(marriage_sacrament__civic_pastoral_reading, tribunal_officials_and_canonists).
narrative_ontology:constraint_victim(marriage_sacrament__civic_pastoral_reading, divorced_and_remarried_catholics).
narrative_ontology:constraint_vindicates(marriage_sacrament__civic_pastoral_reading, primacy_of_informed_conscience).
narrative_ontology:constraint_vindicates(marriage_sacrament__civic_pastoral_reading, subsidiarity_in_pastoral_governance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue the authentic interpretations, responses and documents that define the pastoral pathway: the 2015 procedural reform, Amoris Laetitia and its contested footnotes, the 2016-2017 endorsement of episcopal guidelines, and the disciplinary measures restricting the traditional liturgy. They retain formal authority to interpret marriage doctrine while insisting that nothing in the discipline has changed; their rulings bind local bishops who implement them unevenly.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, apostolic_see_dicasteries, agenda_setter,
    institutional, generational, constrained, global).

% Sit as local judges and pastors under the 2015 reform, competent to decide annulment cases in the briefer process and to set guidelines on admitting the remarried to communion. Their guidelines diverge sharply across conferences: some permit individual discernment, some require continence, some stay silent. They hold the authority to interpret and the burden of being judged inconsistent; a bishop who restricts traditionalist communities is praised in one conference and criticized in another.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, diocesan_bishops, agenda_setter,
    institutional, generational, constrained, national).

% Staff and argue the annulment cases: judges, defenders of the bond, advocates, canon lawyers. They collect fees from petitioners where dioceses charge them and exercise professional discretion over which cases proceed and on what grounds (psychic incapacity, defect of consent, lack of canonical form). Their standing tracks the volume and complexity of the process; they are the technicians who translate doctrinal claims into case outcomes.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, tribunal_officials_and_canonists, agenda_setter,
    organized, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(marriage_sacrament__civic_pastoral_reading, tribunal_officials_and_canonists, beneficiary).

% The people the pastoral reading addresses: their marriages have civilly ended and they have remarried without a declaration of nullity. Under the discernment pathway they may receive communion after conversation with a priest, though the pathway depends on the diocese where they live. Those who petition a tribunal instead pay in fees, waiting and intrusive psychological examination, and must show that the marriage was null from the beginning rather than that it failed. Leaving the Church is costly to family and identity, and the remedy depends on officials they cannot influence.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, divorced_and_remarried_catholics, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(marriage_sacrament__civic_pastoral_reading, divorced_and_remarried_catholics, payer).

% Lay communities and the priests who serve them, whose religious identity is bound to the doctrinal form as stated: a ratified, consummated sacramental marriage cannot be dissolved by any power on earth. They see the pastoral pathway as a de facto Catholic divorce and the doctrine as relativized while being declared unchanged. They can attend the traditional liturgy where permitted, join traditionalist societies or the SSPX, or move to an Eastern rite, but they cannot leave the Church without dissolving their identity; they pay by being ruled by an authority they believe has abandoned its own teaching.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, traditional_catholics, payer,
    moderate, generational, identity_locked, global).

% The former partners in annulment cases: notified, usually unrepresented, often unaware of the grounds on which their marriage is being declared never to have existed. A declaration alters their sacramental status without their consent and is practically unappealable by them. They would have something to say about whether the marriage was real; the process does not require that they be heard.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, respondent_spouses, excluded,
    powerless, biographical, trapped, local).

% The interpretive community that argues both readings: some hold that the pastoral approach is a legitimate development of doctrine, others that it is a rupture. Their disputes over continuity supply the arguments the magisterium and its critics both use; they neither set the discipline nor bear its costs.
narrative_ontology:constraint_stakeholder(marriage_sacrament__civic_pastoral_reading, moral_theologians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_sacrament__civic_pastoral_reading, divorced_and_remarried_catholics).
narrative_ontology:fixing_cost_class(marriage_sacrament__civic_pastoral_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared framework for a community committed to lifelong marriage to handle the fact that marriages fail: adjudicating whether a bond ever existed, accompanying penitents, and keeping the sacraments available to people whose family life has broken and reformed. It also coordinates Catholic marriage with civil marriage, since in many jurisdictions the canonical form carries civil effects.
% TRANSFER_FUNCTION: Moves normative certainty from laity whose religious identity rests on the doctrinal form to the institution's discretionary flexibility and to the sacramental access of Catholics in irregular unions; also moves fees, waiting time and evidentiary burden from diocesan tribunals onto petitioning spouses.
% ABSENT_VOICES: Respondent spouses in nullity cases, notified but rarely represented and bound by a declaration they cannot practically appeal; spouses in abusive marriages, for whom the ideal of indissolubility is a cost the documents address only reluctantly; non-Catholic partners bound by Catholic marital form without a voice in its interpretation.
% DISAPPEARANCE_RATIONALE: If the pastoral reading vanished overnight, the internal-forum pathway to communion would close for remarried Catholics, tribunals would revert to stricter jurisprudence, diocesan programs built around the discernment documents would be dismantled, and the traditionalist grievance would lose its object. The post-2015 procedural reforms are embedded in canon law, so the sibling reading's world would not be restored intact either; the parties dispute how much would change, but the stakeholders' arrangements plainly depend on this reading.
% FOUNDING_PROBLEM: How to keep the Church's teaching on the permanence of marriage while caring for Catholics whose marriages have failed, who were excluded from the sacraments under the strict discipline, and whose families and consciences could not simply be abandoned.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests the problem from its own seat, but it is corroborated outside the benefiting parties by family sociology (divorce and remarriage rates among Catholics approach those of the general population), by tribunal caseload statistics, and by the traditionalist critics, who agree the problem is live while disputing that the pastoral reading solves it rather than dissolving the norm.
narrative_ontology:disappearance_verdict(marriage_sacrament__civic_pastoral_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_sacrament__civic_pastoral_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_sacrament__civic_pastoral_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_sacrament__civic_pastoral_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_sacrament__civic_pastoral_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_sacrament__civic_pastoral_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_sacrament__civic_pastoral_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_sacrament__civic_pastoral_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: moderate because the reading delivers genuine pastoral coordination (a pathway for the failed-marriage population, a conscience-based framework) while consuming a resource it does not replenish, the normative clarity of the doctrinal form. Suppression is 0.54: the coercive load never disappears, it changes target, from the remarried excluded before the reforms to traditionalist communities after 2015-2021. Theater ratio is 0.45: the language of accompaniment is functional for many penitents but performative for the institution, which continues to declare marriages null at scale while insisting indissolubility is unchanged. Accessibility collapse is 0.45: real alternatives persist (traditionalist societies, Eastern Churches, civil marriage, exit), which is why the constraint must be actively enforced rather than being self-evident. Resistance is 0.60: the traditionalist minority is organized, vocal and identity-committed, while ordinary Catholics simply exit or ignore. Early time points describe the pre-reform discipline the reading responds to; the reading's own structure consolidates from the 1983 code through the 2015-2016 reforms. All tracked metrics share one time grid (0, 10, 20, 30, 40, 50, 60).
 *
 * PERSPECTIVAL GAP:
 *   From the dicasteries' seat the arrangement is continuity of doctrine with a renewal of mercy; from the tribunal's seat it is a professional and judicial process whose expansion is legitimate expertise; from the remarried Catholic's seat it is a conditional, location-dependent concession that still requires proving one's marriage never existed; from the traditionalist's seat the same acts are a doctrinal rupture conducted under a continuity narrative; from the respondent spouse's seat it is a determination made about their life without their voice. The engine computes these divergences from power, exit and role data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The remarried Catholics are the declared beneficiaries: the pastoral pathway exists to restore their sacramental access, so their d sits toward the beneficiary end, modulated upward by constrained exit (they cannot easily leave the Church or choose their diocese). The traditional Catholics are the declared victims: doctrinal stability is the resource consumed by the pathway, and their identity-locked exit keeps them inside a constraint that costs them what they most value, so their d sits near the full-target end. Tribunal officials sit near symmetric: they administer the constraint, collect its fees and status, and absorb its bureaucratic burden. Respondent spouses sit at the target end without beneficiary compensation, but as an excluded seat they are commentary-grade only and do not feed the derivation. Dicasteries and bishops sit near the beneficiary end as setters, with their authority eroded by inconsistent enforcement keeping them short of full beneficiary.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabeling risk runs in two directions. Read from the institution's self-description, the constraint is a rope: a merciful coordination of conscience and sacrament. Read from the traditionalist seat, it is a snare: a doctrinal shell maintained to extract legitimacy while its content is spent. The authored structural data support neither extreme: there is a genuine coordination function (beneficiaries receive real access; the pathway addresses a real problem), and there is genuine asymmetric extraction requiring active enforcement (tribunals, canonical penalties, liturgical restrictions). That combination is tangled rope. The mandatrophy question is whether the pastoral function has atrophied into institutional self-maintenance: the theater ratio (0.45) records a substantial performative component without reaching the piton profile, and the founding problem is live rather than dead, since failed marriages and the demand for sacramental access are not going away. The R5 mismatch check does not fire (status live, verdict world_rearranges).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint instantiates the civic_pastoral_reading of the marriage_sacrament kernel. What would the sibling hierarchical_indissolubility_reading change structurally?',
    'Read the sibling story: it treats the sacramental bond as an ontological reality, indissolubility as constitutive rather than aspirational, and adjudication as the hierarchy''s exclusive competence.',
    'Under the sibling reading the victim set shifts from doctrinally anchored laity to spouses seeking release from valid bonds; the beneficiaries shift from the remarried to the hierarchy and the tribunal; and extractiveness falls for traditionalists while rising for petitioners.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: what the sibling reading would change.').

omega_variable(
    kernel_disagreement_locus,
    'Where is the disagreement between the readings located: in the ontological status of the bond, in the locus of adjudication (hierarchy vs. conscience), or in the interpretation of the same canonical texts?',
    'Canonical and theological analysis of the texts both readings cite (canon 1141, Rota jurisprudence on consensual incapacity, Amoris Laetitia chapter 8 and its footnotes).',
    'If interpretive, both readings can claim continuity with the kernel and the conflict is a dispute over one commitment; if ontological, the readings instantiate structurally different constraints with different victim sets and different epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'Locus of the disagreement between the readings.').

omega_variable(
    doctrinal_continuity_vs_change,
    'Has the kernel itself changed under the continuity narrative, or only its application?',
    'Textual and reception analysis of the magisterial documents (Amoris Laetitia 300-305 and footnote 351, the 2016 Buenos Aires guidelines and their papal endorsement, the 2023-2024 synodal process).',
    'If the kernel changed, this reading exerts repudiation pressure on the sibling rather than coexisting with it, and extraction from traditional laity is higher than the authored 0.55 because the normative form itself, not only its application, has been spent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrinal_continuity_vs_change, conceptual, 'Whether the pastoral reading changes the kernel or only its application.').

omega_variable(
    enforcement_inconsistency,
    'Is the divergent enforcement across dioceses and bishops'' conferences a legitimate exercise of subsidiarity or evidence of institutional authority erosion?',
    'Comparative analysis of diocesan guidelines and tribunal practice after 2016: uniformity of practice would support doctrinal stability with local discretion; divergence on sacramental admission would support erosion.',
    'If erosion, the constraint''s coordination function is weaker and the extraction from laity who expect a unified magisterium is higher than authored; if subsidiarity, the coordination function is stronger and the institutional cost lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_inconsistency, empirical, 'Subsidiarity versus authority erosion in enforcement.').

omega_variable(
    suppression_target_ambiguity,
    'Is the constraint''s suppression now directed primarily at traditionalist dissent, or does it remain directed at the remarried excluded from the sacraments?',
    'Track canonical penalties, liturgical restrictions and disciplinary actions by target group over the interval; the single suppression scalar cannot distinguish targets.',
    'If suppression is now primarily applied to traditionalists, the victim role is confirmed and effective extraction toward them is higher than the scalar suggests; if it remains applied to the remarried, the pastoral reading''s coordination achievement is weaker.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_target_ambiguity, empirical, 'Which population the suppression is applied to.').

omega_variable(
    conscience_formation_ambiguity,
    'Does the discernment pathway form conscience, or does it ratify whatever conscience already holds?',
    'Examination of confessional practice and diocesan guidelines: whether discernment involves substantive transformation of judgment or only the recognition of existing convictions.',
    'If it merely ratifies, the theater ratio is higher than authored and the reading approaches a legitimating cover for de facto divorce; if it forms, the coordination function is real and extraction lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conscience_formation_ambiguity, empirical, 'Whether discernment forms or ratifies conscience.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_sacrament__civic_pastoral_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_sacrament__civic_pastoral_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(marr_tr_t10, marriage_sacrament__civic_pastoral_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(marr_tr_t20, marriage_sacrament__civic_pastoral_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(marr_tr_t30, marriage_sacrament__civic_pastoral_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(marr_tr_t40, marriage_sacrament__civic_pastoral_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(marr_tr_t50, marriage_sacrament__civic_pastoral_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement(marr_tr_t60, marriage_sacrament__civic_pastoral_reading, theater_ratio, 60, 0.45).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(marr_be_t10, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(marr_be_t20, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(marr_be_t30, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(marr_be_t40, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(marr_be_t50, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 50, 0.54).
narrative_ontology:measurement(marr_be_t60, marriage_sacrament__civic_pastoral_reading, base_extractiveness, 60, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(marr_su_t10, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 10, 0.68).
narrative_ontology:measurement(marr_su_t20, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 20, 0.66).
narrative_ontology:measurement(marr_su_t30, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 30, 0.62).
narrative_ontology:measurement(marr_su_t40, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(marr_su_t50, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 50, 0.5).
narrative_ontology:measurement(marr_su_t60, marriage_sacrament__civic_pastoral_reading, suppression_requirement, 60, 0.54).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_sacrament__civic_pastoral_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_sacrament__civic_pastoral_reading, marriage_sacrament__hierarchical_indissolubility_reading).

% DUAL FORMULATION NOTE:
% The marriage_sacrament kernel decomposes into two readings that share texts and sacraments but differ in epsilon: this civic-pastoral reading treats indissolubility as an ideal administered through pastoral discernment (moderate extraction, victim set of doctrinally anchored laity), while the hierarchical-indissolubility reading treats the bond as constitutive and adjudicated by the hierarchy (lower extraction for traditionalists, higher for petitioners). Both stories link to each other; neither is a measurement basis for the other.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
