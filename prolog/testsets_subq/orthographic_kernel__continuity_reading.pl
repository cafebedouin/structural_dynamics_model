% ============================================================================
% CONSTRAINT STORY: orthographic_kernel__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_kernel__continuity_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: orthographic_kernel__continuity_reading
 *   human_readable: Arabic-Script Continuity versus the 1928 Latin Mandate (continuity reading)
 *   domain: political_linguistics/state_formation/commitment_systems
 *
 * SUMMARY:
 *   On 1 November 1928 the Turkish parliament replaced the Arabic-script
 *   Ottoman alphabet with a Latin-derived one, and the state taught the new
 *   letters in a national campaign, then required them in schools, courts,
 *   newspapers, and official documents. This story is the continuity reading
 *   of that orthographic commitment. It holds that the Arabic script carries
 *   Ottoman cultural continuity and the Islamic textual tradition: the
 *   written past, the religious sciences, and the literary memory of the
 *   empire were transmitted in it, so a change of script is a change in who
 *   can read the past, not merely a change in how words are spelled. The
 *   reading does not deny that Ottoman Turkish in Arabic letters was hard to
 *   learn and expensive to print; it denies that the difficulty required the
 *   disposal of a class and the removal of a tradition's medium from public
 *   life. The metrics describe the settlement as it operated: real
 *   coordination gains in legibility and print economy, concentrated losses
 *   borne by the medrese-trained literate class, the dervish orders, and
 *   non-Turkish Muslim communities, and enforcement by a state that
 *   afterwards became the custodian of the Quran in the very script it had
 *   removed from everything else.
 *
 * KEY AGENTS:
 *   - kemalist_reform_leadership: agenda setter (institutional/arbitrage) - writes and enforces the script law, runs the campaign, staffs the new language institutions
 *   - republican_modernizing_elite: primary beneficiary (organized/mobile) - inherits the professions and the credential the new script confers
 *   - latin_script_publishing_strata: secondary beneficiary (organized/mobile) - print, textbook, and newspaper producers whose costs fall with the new alphabet
 *   - diyanet_religious_administration: agenda setter and beneficiary (institutional/constrained) - administers the mosques and the Arabic-script Quran that the state prints
 *   - ottoman_ulema_scribal_class: primary target (moderate/identity_locked) - medrese scholars, scribes, and calligraphers whose medium is outlawed in public life
 *   - sufi_order_transmitters: target (powerless/constrained) - clandestine copyists and teachers of the banned orders
 *   - kurdish_and_arabic_speaking_communities: target (powerless/constrained) - lose the script of their own languages although the reform was justified as Turkish
 *   - comparative_script_reform_scholars: analytical observer (analytical/analytical) - compare Turkish, Soviet, Japanese, Korean, Hebrew, and Chinese writing reforms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_kernel__continuity_reading, 0.58).
domain_priors:suppression_score(orthographic_kernel__continuity_reading, 0.45).
domain_priors:theater_ratio(orthographic_kernel__continuity_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_kernel__continuity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(orthographic_kernel__continuity_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(orthographic_kernel__continuity_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_kernel__continuity_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(orthographic_kernel__continuity_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_kernel__continuity_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_kernel__continuity_reading, "Arabic-Script Continuity versus the 1928 Latin Mandate (continuity reading)").
narrative_ontology:topic_domain(orthographic_kernel__continuity_reading, "political_linguistics/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(orthographic_kernel__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_kernel__continuity_reading, 'fba3cd53-adc7-43cb-bf2a-d504bda621c3').
narrative_ontology:cs_kernel_codification('fba3cd53-adc7-43cb-bf2a-d504bda621c3', formalized).
narrative_ontology:cs_authority_grounding('fba3cd53-adc7-43cb-bf2a-d504bda621c3', extraction).
narrative_ontology:cs_interpretation_layer_present('fba3cd53-adc7-43cb-bf2a-d504bda621c3').
narrative_ontology:cs_reading_relation('fba3cd53-adc7-43cb-bf2a-d504bda621c3', orthographic_kernel__modernization_reading, influences).
narrative_ontology:cs_reading_relation('fba3cd53-adc7-43cb-bf2a-d504bda621c3', orthographic_kernel__rupture_reading, coexists_with).
narrative_ontology:cs_axiom('fba3cd53-adc7-43cb-bf2a-d504bda621c3', foundational, sacred_text_medium_outside_state_jurisdiction).
narrative_ontology:cs_axiom_status(sacred_text_medium_outside_state_jurisdiction, holdable).
narrative_ontology:cs_axiom_grounding('fba3cd53-adc7-43cb-bf2a-d504bda621c3', sacred_text_medium_outside_state_jurisdiction, deontological).
narrative_ontology:cs_axiom('fba3cd53-adc7-43cb-bf2a-d504bda621c3', foundational, letterform_constitutes_transmission).
narrative_ontology:cs_axiom_status(letterform_constitutes_transmission, holdable).
narrative_ontology:cs_axiom_grounding('fba3cd53-adc7-43cb-bf2a-d504bda621c3', letterform_constitutes_transmission, theological).
narrative_ontology:cs_axiom('fba3cd53-adc7-43cb-bf2a-d504bda621c3', secondary, hand_copying_is_the_only_legitimate_transmission).
narrative_ontology:cs_axiom_status(hand_copying_is_the_only_legitimate_transmission, overridden).
narrative_ontology:cs_axiom_grounding('fba3cd53-adc7-43cb-bf2a-d504bda621c3', hand_copying_is_the_only_legitimate_transmission, conventional).
narrative_ontology:cs_reference_frame('fba3cd53-adc7-43cb-bf2a-d504bda621c3', ottoman_islamic_textual_continuity).
narrative_ontology:cs_drift_state('fba3cd53-adc7-43cb-bf2a-d504bda621c3', contemporary_revival_era, gap(codification_collapse, substantial, false)).
narrative_ontology:cs_created_at('fba3cd53-adc7-43cb-bf2a-d504bda621c3', '').
narrative_ontology:cs_kernel_id(orthographic_kernel__continuity_reading, orthographic_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_kernel__continuity_reading, republican_modernizing_elite).
narrative_ontology:constraint_beneficiary(orthographic_kernel__continuity_reading, latin_script_publishing_strata).
narrative_ontology:constraint_victim(orthographic_kernel__continuity_reading, ottoman_ulema_scribal_class).
narrative_ontology:constraint_victim(orthographic_kernel__continuity_reading, sufi_order_transmitters).
narrative_ontology:constraint_victim(orthographic_kernel__continuity_reading, kurdish_and_arabic_speaking_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(orthographic_kernel__continuity_reading, diyanet_religious_administration).
narrative_ontology:constraint_vindicates(orthographic_kernel__continuity_reading, turkish_arabic_orthographic_mismatch).
narrative_ontology:constraint_vindicates(orthographic_kernel__continuity_reading, state_monopoly_over_textual_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the 1928 alphabet law, runs the national schools campaign, and staffs the language and education institutions that administer it. It decides which scripts may appear in schools, courts, newspapers, and official documents, and it prosecutes those who teach outside the permitted script. Unlike everyone else in the story, it can revise the rule it enforces, and it holds the offices that define what counts as literacy.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, kemalist_reform_leadership, agenda_setter,
    institutional, generational, arbitrage, national).

% The teachers, lawyers, officials, journalists, academics, and doctors who staff the expanded state school system and the urban professions. The new script is the credential they already hold, and the old one is the closed door behind which their competitors stand. They collect state employment, publishing access, and professional standing from the settlement, and they can move between institutions without ever losing literacy.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, republican_modernizing_elite, beneficiary,
    organized, generational, mobile, national).

% Printers, newspaper owners, booksellers, and textbook publishers working in the new alphabet. Composing Ottoman Turkish with its hundreds of letter forms was slow and costly; Latin letters cut their production costs and, as schooling expands, widen their market. They do not administer the law, but their business grows because of it, and they can shift between press, print, and educational publishing as demand moves.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, latin_script_publishing_strata, beneficiary,
    organized, biographical, mobile, national).

% The state office that administers mosques, prayer leaders, and Quran courses, and that prints and distributes the Quran in Arabic script. It enforces the Latin-script school system for everything else while being the principal authorized custodian of the one Arabic-script corpus in mass circulation. It gains institutional standing from that custody and is bound by the same state that grants it: it may not permit the old script in the domains the 1928 law closed.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, diyanet_religious_administration, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(orthographic_kernel__continuity_reading, diyanet_religious_administration, beneficiary).

% Medrese-trained scholars, court scribes, chancery clerks, and calligraphers whose working life consisted of writing and reading the Ottoman text. Within a year their skill becomes illegal to teach in public and useless in official employment; they cannot carry it into the new script, because the new script is precisely the abandonment of theirs. They can take other work, copy manuscripts privately for communities that still want them, or teach in secret, but their standing cannot be recovered in the new medium, because the new medium defines their expertise as obsolete.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, ottoman_ulema_scribal_class, payer,
    moderate, biographical, identity_locked, national).

% Members of the dervish orders, banned as organizations in 1925, who keep liturgies, poetry, and religious texts in written form. They copy manuscripts by hand, teach small circles in private homes, and pass books to trusted students. Holding the wrong book can bring prosecution, and they cannot publish or open a school, but they can move between circles and keep the text alive without the state's permission.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, sufi_order_transmitters, payer,
    powerless, generational, constrained, national).

% Communities whose own languages were also written in Arabic script, and who lost that script in public life although the reform was argued as a Turkish measure. Kurdish in Arabic script was later banned in publications, and letters used mainly in Kurdish were restricted for decades. They cannot print their language in the script they use for religious texts without state permission, and the reform gave them no usable replacement: it took a script away rather than supplying one.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, kurdish_and_arabic_speaking_communities, payer,
    powerless, generational, constrained, regional).

% Historians and linguists who study writing reforms together: Turkey 1928, Soviet latinization and later cyrillization, Japanese writing reform, Korean hangul promotion, the Hebrew revival, Chinese simplification. They have no stake in the outcome, but their comparisons bear on the causal claims: several societies kept Arabic script and raised literacy, and changing scripts did not by itself produce modernization.
narrative_ontology:constraint_stakeholder(orthographic_kernel__continuity_reading, comparative_script_reform_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_kernel__continuity_reading, kemalist_reform_leadership).
narrative_ontology:fixing_cost_class(orthographic_kernel__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single written standard for Turkish that represents its vowels, can be typeset cheaply, and is shared with the international scientific and technical press, concentrating school instruction, publishing, and administration on one orthography.
% TRANSFER_FUNCTION: Moves textual authority, and the status attached to literacy, from the medrese-trained scholars and chancery scribes to the state's schools, universities, language institutions, and religious administration; moves the Ottoman written record out of ordinary circulation into archives and specialist custody; and moves print production into Latin-letter publishing houses.
% ABSENT_VOICES: The Ottoman literate class, the dervish orders, and the Kurdish and Arabic-speaking communities had no seat when the script was decided: the medreses had been closed in 1924, the lodges banned in 1925, and the 1928 law passed in a single session after a campaign in which the ulema's institutions had already been dismantled. Rural women, whose schooling was the most limited, were also absent. The archive itself cannot testify in the new script.
% DISAPPEARANCE_RATIONALE: Every statute, court record, textbook, newspaper, street sign, and digital text in Turkey is in the Latin alphabet, and reversing it would mean retraining the whole literate population and re-typesetting the legal and educational corpus. The Ottoman archive would become everyday reading again, and the Arabic-script religious texts, which are now the only mass-circulating material in the old script, would stop being exceptional.
% FOUNDING_PROBLEM: Ottoman Turkish in Arabic letters was hard to learn and costly to print: vowels were largely unwritten, letter forms multiplied in composition, literacy was confined to a small class, and the administrative and technical literature was cut off from the European scientific press.
% FOUNDING_PROBLEM_CORROBORATION: The republican side attests the problem from inside the state's own institutions and its 1928 literacy figures, roughly a tenth of the population. Outside the benefiting parties, Ottomanists and comparative literacy research attest that the problem was real but not uniquely solved by script change: Iran and Egypt raised literacy in Arabic script, Japan modernized without Latin letters, and Turkish literacy stayed low for decades after 1928. The continuity reading's claim that the problem served as a warrant for severance is attested by religious communities and manuscript scholars, not by the state.
narrative_ontology:disappearance_verdict(orthographic_kernel__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_kernel__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_kernel__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_kernel__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_kernel__continuity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_kernel__continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(orthographic_kernel__continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(orthographic_kernel__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The endpoint values describe the settlement as it stands: extractiveness 0.58, because the loss is real and concentrated but the coordination gain is also real and general; suppression 0.45, because the coercive enforcement that peaked in 1928-1935 has relaxed while legal boundaries on the script remain; theater 0.3, because the ceremonial apparatus of alphabet monuments, campaign imagery, and annual celebrations is a thin layer over a working infrastructure; accessibility collapse 0.72, because no alternative orthography is a live option for the written public sphere; resistance 0.35, because opposition now runs through revival and religious transmission rather than refusal. The measurement series runs on a single shared grid of seven points (1928, 1935, 1950, 1960, 1980, 2000, 2010) so every metric is authored at every examined time: base extractiveness peaks in 1935, when the language institutions, the university reform, and the Arabic call-to-prayer ban were compounding the 1928 dispossession, falls after 1950 when the Democrat government restored the Arabic call to prayer and eased religious publication, rises again through the 1980 coup and the 1997 process, and falls modestly after 2002 as headscarf and language restrictions were eased. Suppression requirement follows the same shape more sharply, from 0.85 at 1928 to 0.45 at 2010, tracking the state's enforcement capacity against the script boundary rather than the script itself: after 1950 the coercion is directed at transmission of the Arabic-script religious and Kurdish corpus, not at a plausible restoration of Ottoman orthography. Theater ratio stays low throughout because the arrangement's maintenance is infrastructural, through schools, presses, and archives, rather than ritual.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge by their relation to the medium. From the leadership's seat the reform is a completed modernization with a residual religious sector; from the publishing strata's seat it is a cost reduction; from the ulema's seat it is a professional extinction in which the same day that made schoolchildren literate made them illiterate; from the sufi orders' seat it is a continuing prohibition; and from the Kurdish and Arabic speakers' seat it is a prohibition that was never justified by their own language. The modernizing elite and the Ottoman scribal class hold comparable formal power, organized versus moderate, and opposite directionalities, because one's credential is the other's disqualification. The Diyanet's seat is the sharpest: it administers the state's Quran printing in Arabic script while enforcing the Latin-script school system, so its relation to the constraint is split between agenda-setting and collecting.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value flows toward the agent: the republican modernizing elite and the Latin-script publishing strata collect positions, markets, and credentials from the settlement, so their directionality sits near the beneficiary end, and their mobility, the ability to move between institutions without losing literacy, pulls them further that way. Victims are declared where cost flows toward the agent: the Ottoman ulema and scribal class bear a concentrated, identity-bound loss, and their identity-locked exit holds them near the full-target end; the sufi transmitters bear a diffuse and continuing one under constraint; and the Kurdish and Arabic-speaking communities bear a loss of their own languages' written medium that the reform's Turkish justification never addressed, at regional scope. The Diyanet sits between: institutional power with constrained exit, administering the one Arabic-script domain the state preserves, which is why its position cannot be read off its role alone.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem here is a false summit on one side and a false snare on the other. The settlement is presented as a completed modernization, as though Latin letters were simply what Turkish had always needed and the Ottoman literate class were a doomed remnant rather than a party that was disposed of; a mountain claim would let that framing pass. The opposite error is to read pure cultural destruction, which would miss that the new orthography did solve a real coordination problem: Turkish vowels are now written, type is cheap, and schoolchildren learn to read in months rather than years. The tangled-rope claim keeps both, a genuine coordination function and an asymmetric transfer through the same structure. The genealogy matters to that judgment: the founding problem of low literacy and hard print was real in 1928, but its status is contested, because literacy stayed low for decades after the change and comparable Arabic-script societies raised it without changing scripts. If the founding problem is dead and the arrangement persists anyway, the settlement is closer to a capture; if it is live, the coordination half is doing real work. The evidence supports the contested verdict rather than either pole.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is the continuity reading of the orthographic kernel; which structural element do the kernel''s readings actually contest?',
    'Compare the readings'' beneficiary and victim declarations, extractiveness, and per-seat classifications; a difference confined to narrative framing means the kernel is a difference of opinion, while a difference in seats or extractiveness means the readings instantiate genuinely distinct constraints.',
    'If the readings differ only in framing, the kernel decomposition adds no structural information and the family should collapse to one constraint with an observer axis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-frame uncertainty: where the orthographic kernel''s readings divide.').

omega_variable(
    referent_selection,
    'Is the arrangement under contest the Ottoman Arabic-script order or the post-1928 Latin-script settlement?',
    'Apply the epsilon-referent rule: measure the standing arrangement the reading is about, not the arrangement the reading would prefer. This file measures the settlement; a companion reading could measure the Ottoman order.',
    'Reversing the referent would make the Ottoman literate class beneficiaries and the mass of Ottoman subjects the bearers of cost, inverting the directionality of the ulema seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(referent_selection, conceptual, 'Which arrangement extractiveness is measured against.').

omega_variable(
    literacy_causality,
    'Did the script change cause the rise in Turkish literacy, or did mass schooling, urbanization, and print expansion do the work?',
    'Compare literacy trajectories across script regimes (Iran, Egypt, Japan) and decompose the Turkish series into schooling, urbanization, and script effects; the 1928-1950 Turkish segment is the key evidence.',
    'If the script change contributed little, the coordination justification weakens and the extraction reading dominates; if it contributed much, the settlement''s coordination half is substantial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(literacy_causality, empirical, 'Whether Latin script or schooling drove Turkish literacy.').

omega_variable(
    suppression_mechanism,
    'Is the burden on the Ottoman literate class structural, because the archive''s medium changed, or internalized, because the class came to regard the old script as backward?',
    'Trace post-1950 transmission: if Arabic-script copying and Quran instruction persisted while coercion was low, the suppression is structural; if the descendants of the ulema voluntarily abandoned the old script, it was internalized.',
    'If internalized, the effective suppression is higher than the measured enforcement and the ulema''s exit reads as identity_locked rather than constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of the scribal class.').

omega_variable(
    archive_access_asymmetry,
    'What share of the Ottoman written record is accessible only to specialists rather than to the Turkish public?',
    'Compare Latin-transliteration editions and scholarly catalogs against manuscript holdings, and measure public digital access to Ottoman-script materials.',
    'High asymmetry supports the continuity reading''s severance claim; low asymmetry supports the claim that transliteration preserves access and the script change was a technical convenience.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(archive_access_asymmetry, empirical, 'Whether the Ottoman archive is public or specialist-only.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_kernel__continuity_reading, 1928, 2010).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orthographic_continuity_tr_t1928, orthographic_kernel__continuity_reading, theater_ratio, 1928, 0.2).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t1928, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t1935, orthographic_kernel__continuity_reading, theater_ratio, 1935, 0.35).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t1935, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t1950, orthographic_kernel__continuity_reading, theater_ratio, 1950, 0.22).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t1950, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t1960, orthographic_kernel__continuity_reading, theater_ratio, 1960, 0.25).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t1960, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t1980, orthographic_kernel__continuity_reading, theater_ratio, 1980, 0.3).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t1980, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t2000, orthographic_kernel__continuity_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t2000, observed).
narrative_ontology:measurement(orthographic_continuity_tr_t2010, orthographic_kernel__continuity_reading, theater_ratio, 2010, 0.3).
narrative_ontology:measurement_basis(orthographic_continuity_tr_t2010, observed).

% Extraction over time
narrative_ontology:measurement(orthographic_continuity_be_t1928, orthographic_kernel__continuity_reading, base_extractiveness, 1928, 0.5).
narrative_ontology:measurement_basis(orthographic_continuity_be_t1928, observed).
narrative_ontology:measurement(orthographic_continuity_be_t1935, orthographic_kernel__continuity_reading, base_extractiveness, 1935, 0.66).
narrative_ontology:measurement_basis(orthographic_continuity_be_t1935, observed).
narrative_ontology:measurement(orthographic_continuity_be_t1950, orthographic_kernel__continuity_reading, base_extractiveness, 1950, 0.6).
narrative_ontology:measurement_basis(orthographic_continuity_be_t1950, observed).
narrative_ontology:measurement(orthographic_continuity_be_t1960, orthographic_kernel__continuity_reading, base_extractiveness, 1960, 0.58).
narrative_ontology:measurement_basis(orthographic_continuity_be_t1960, observed).
narrative_ontology:measurement(orthographic_continuity_be_t1980, orthographic_kernel__continuity_reading, base_extractiveness, 1980, 0.62).
narrative_ontology:measurement_basis(orthographic_continuity_be_t1980, observed).
narrative_ontology:measurement(orthographic_continuity_be_t2000, orthographic_kernel__continuity_reading, base_extractiveness, 2000, 0.66).
narrative_ontology:measurement_basis(orthographic_continuity_be_t2000, observed).
narrative_ontology:measurement(orthographic_continuity_be_t2010, orthographic_kernel__continuity_reading, base_extractiveness, 2010, 0.58).
narrative_ontology:measurement_basis(orthographic_continuity_be_t2010, observed).

% Suppression requirement over time
narrative_ontology:measurement(orthographic_continuity_su_t1928, orthographic_kernel__continuity_reading, suppression_requirement, 1928, 0.85).
narrative_ontology:measurement_basis(orthographic_continuity_su_t1928, observed).
narrative_ontology:measurement(orthographic_continuity_su_t1935, orthographic_kernel__continuity_reading, suppression_requirement, 1935, 0.8).
narrative_ontology:measurement_basis(orthographic_continuity_su_t1935, observed).
narrative_ontology:measurement(orthographic_continuity_su_t1950, orthographic_kernel__continuity_reading, suppression_requirement, 1950, 0.45).
narrative_ontology:measurement_basis(orthographic_continuity_su_t1950, observed).
narrative_ontology:measurement(orthographic_continuity_su_t1960, orthographic_kernel__continuity_reading, suppression_requirement, 1960, 0.45).
narrative_ontology:measurement_basis(orthographic_continuity_su_t1960, observed).
narrative_ontology:measurement(orthographic_continuity_su_t1980, orthographic_kernel__continuity_reading, suppression_requirement, 1980, 0.6).
narrative_ontology:measurement_basis(orthographic_continuity_su_t1980, observed).
narrative_ontology:measurement(orthographic_continuity_su_t2000, orthographic_kernel__continuity_reading, suppression_requirement, 2000, 0.68).
narrative_ontology:measurement_basis(orthographic_continuity_su_t2000, observed).
narrative_ontology:measurement(orthographic_continuity_su_t2010, orthographic_kernel__continuity_reading, suppression_requirement, 2010, 0.45).
narrative_ontology:measurement_basis(orthographic_continuity_su_t2010, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_kernel__continuity_reading, information_standard).
narrative_ontology:affects_constraint(orthographic_kernel__continuity_reading, orthographic_kernel__modernization_reading).
narrative_ontology:affects_constraint(orthographic_kernel__continuity_reading, orthographic_kernel__rupture_reading).

% DUAL FORMULATION NOTE:
% The orthographic kernel decomposes into three readings of the 1928 script reform, linked as a family. This file is the continuity reading: it locates the cost in the Ottoman literate class, the dervish orders, and non-Turkish Muslim communities, and treats the modernization payoff as a contested path. The readings share the same 1928 commitment as their object and differ in how the referent is assessed and in the beneficiary and victim structure, not in the historical facts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
