
# ============================================================
# CHAPTER 1: INCREMENTAL NPF PROMPT BUILDER
# Revised role-based prompting: Expert policy analyst persona
# ============================================================

# Experimental conditions:
# P0 = NPF definitions + coding rules (zero-shot)
# P1 = P0 + few-shot examples
# P2 = P1 + expert policy analyst persona
# P3 = P2 + sequential event-first extraction
# P4 = P3 + whole-narrative verification
# P4_moral_diagnostic = P3 + moral-specific verification


# ------------------------------------------------------------
# 1. OUTPUT SCHEMA
# ------------------------------------------------------------

npf_schema <- paste0(
  'Return ONE JSON object with exactly these fields ',
  '(use JSON null for genuinely absent items):\n',

  '{"event": "short neutral ESA policy-event label or null",',
  '"event_description": "brief event description or null",',
  '"setting": "institutional/geographic/political context or null",',
  '"characters": [{"actor":"name","role":"Hero|Villain|Victim"}],',
  '"plot": "causal narrative or null",',
  '"moral": "advocated policy response or null"}\n',

  'When no character roles are supported, ',
  'return an empty characters array [].\n'
)


# ------------------------------------------------------------
# 2. BASELINE NPF CODING RULES
# Applies to P0, P1, P2, and subsequent conditions
# No expert-persona instruction is included here.
# ------------------------------------------------------------

base_rules <- paste0(

  'Extract Narrative Policy Framework (NPF) components ',
  'from the following ESA-related news article ',
  'or Congressional remark.\n',

  'Identify the MAIN ESA-related policy event ',
  '(not the act of reporting or speaking).\n',

  'Event: a short, neutral label for the policy ',
  'action or development.\n',

  'Setting: the institutional, geographic, ',
  'or political context of that event.\n',

  'Characters: narrative actors assigned Hero, ',
  'Villain or Victim only if supported by how ',
  'THIS text portrays them.\n',

  'Hero = actor portrayed as protecting, solving ',
  'or doing right.\n',

  'Villain = actor portrayed as responsible ',
  'for harm or wrongdoing.\n',

  'Victim = actor portrayed as suffering ',
  'harm or threat. A named villain is not required.\n',

  'No species, business or government agency ',
  'has an automatic role; omit unsupported roles.\n',

  'Plot: causal chain of actions and consequences ',
  'actually described, not a guessed cause.\n',

  'Moral: the explicitly advocated or sufficiently ',
  'evidenced preferred policy response; ',
  'otherwise null.\n',

  'Some source texts are informational and ',
  'do not contain an NPF moral.\n',

  'Do not infer advocacy from your own policy ',
  'preferences or external knowledge.\n',

  'Use only the given passage. ',
  'Never fill gaps just to make the story coherent.\n\n'
)


# ------------------------------------------------------------
# 3. FEW-SHOT EXAMPLES
# Introduced at P1 and retained in later conditions
# ------------------------------------------------------------

fewshot_examples <- paste0(

  'WORKED EXAMPLES ',
  '(fictional non-ESA situations; ',
  'do not copy their conclusions):\n',

  'Example A passage: ',
  '"Residents criticized a council proposal ',
  'to close their neighborhood clinic, ',
  'arguing the closure would leave elderly ',
  'patients without nearby care. ',
  'They urged councilors to keep it open."\n',

  'Example A coding: ',
  'event=clinic closure proposal; ',
  'setting=city council/neighborhood; ',
  'characters=Residents [Hero], ',
  'elderly patients [Victim], ',
  'councilors [] (not automatically villains); ',
  'plot=proposed closure could reduce nearby care; ',
  'moral=keep the clinic open.\n',

  'Example B passage: ',
  '"The transport agency published a technical ',
  'report about a bridge inspection ',
  'and scheduled a hearing for next month."\n',

  'Example B coding: ',
  'event=bridge inspection report; ',
  'setting=transport agency; ',
  'characters=[]; plot=null; moral=null ',
  '(no advocacy is expressed).\n\n'
)


# ------------------------------------------------------------
# 4. ROLE-BASED PROMPTING: EXPERT PERSONA
# Introduced ONLY at P2
# Replaces the previous actor-by-actor procedure
# ------------------------------------------------------------

role_procedure <- paste0(

  'EXPERT ROLE PROMPTING:\n',

  'You are an expert policy analyst specializing ',
  'in environmental policy and the ',
  'Narrative Policy Framework.\n',

  'Apply your expertise when extracting ',
  'the NPF components from the passage.\n',

  'Follow the provided coding rules and ',
  'use only information supported ',
  'by the source text.\n\n'
)


# ------------------------------------------------------------
# 5. JOINT EXTRACTION: P0, P1, P2
# ------------------------------------------------------------

build_joint_prompt <- function(
    paragraph,
    stage = c("P0", "P1", "P2")
) {

  stage <- match.arg(stage)

  additions <- if (stage == "P0") {

    ""

  } else {

    paste0(
      fewshot_examples,

      if (stage == "P2") {
        role_procedure
      } else {
        ""
      }
    )
  }

  paste0(
    base_rules,
    additions,
    npf_schema,
    '\nSOURCE PASSAGE:\n"""\n',
    paragraph,
    '\n"""'
  )
}


# ------------------------------------------------------------
# 6. P3: SEQUENTIAL EVENT IDENTIFICATION
# Includes expert-persona role prompting
# ------------------------------------------------------------

# build_event_identification_prompt <- function(paragraph) {

#   paste0(

#     role_procedure,

#     'Identify the SINGLE MAIN ESA-related policy ',
#     'event in U.S. news reporting or ',
#     'Congressional remarks.\n',

#     'Focus on the policy action, ',
#     'not the speech or article itself.\n',

#     #'Use a neutral 1-3 word event label.\n',

#     'Do not add actors, opinions, causes, ',
#     'or outcomes to the short label.\n',

#     'Only use the source passage.\n',

#     'If no ESA event is present, return null.\n',

#     'Return one valid JSON object: ',
#     '{"event":null,"event_description":null} ',
#     '(replace null with the event label ',
#     'and a one-sentence description when present).\n',

#     '\nSOURCE PASSAGE:\n"""\n',
#     paragraph,
#     '\n"""'
#   )
# }

build_event_identification_prompt <- function(paragraph) {

  paste0(

    role_procedure,

    'Identify the MAIN ESA-related policy event or development ',
    'discussed in the source passage, whether from a news article ',
    'or Congressional remark.\n',

    'Focus on the substantive policy issue or development, ',
    'rather than the act of reporting, speaking, or publishing.\n',

    'An event may involve a policy action, regulatory decision, ',
    'legislative proposal, policy change, or substantive ',
    'policy debate related to the Endangered Species Act.\n',

    'If multiple ESA-related developments are discussed, ',
    'identify the one most central to the passage.\n',

    'Provide a concise, neutral event label that accurately ',
    'captures the development without imposing a strict ',
    'word limit.\n',

    'Keep the event label descriptive rather than evaluative. ',
    'Do not include unsupported claims about actors, ',
    'motivations, causes, or consequences.\n',

    'Provide a one-sentence event description explaining ',
    'the identified policy development using only information ',
    'explicitly supported by the passage.\n',

    'Do not invent an event or infer a policy development ',
    'from unrelated wildlife information.\n',

    'If no identifiable ESA-related policy event or ',
    'development is present, return null for both fields.\n',

    'Return ONE valid JSON object with exactly these fields:\n',

    '{"event":null,"event_description":null}\n',

    'Replace null with the event label and event description ',
    'when a supported event is identified.\n',

    '\nSOURCE PASSAGE:\n"""\n',
    paragraph,
    '\n"""'
  )
}


# ------------------------------------------------------------
# 7. P3: EVENT-ANCHORED NPF EXTRACTION
# ------------------------------------------------------------

build_event_anchored_prompt <- function(
    paragraph,
    event,
    event_description
) {

  paste0(

    base_rules,
    fewshot_examples,
    role_procedure,

    'SEQUENTIAL DECOMPOSITION — ',
    'EVENT ALREADY IDENTIFIED:\n',

    'Event type: ', event, '\n',

    'Event description: ',
    event_description, '\n',

    'Use this event as the starting anchor ',
    'while extracting setting, characters, ',
    'plot and moral.\n',

    'Do not force agreement with an ',
    'incorrect event: if the source ',
    'contradicts it, correct the event ',
    'and event_description in the ',
    'final output.\n\n',

    npf_schema,

    '\nSOURCE PASSAGE:\n"""\n',
    paragraph,
    '\n"""'
  )
}


# ------------------------------------------------------------
# 8. P4: VERIFICATION
# Retained unchanged from previous design
# ------------------------------------------------------------

build_verification_prompt <- function(
    paragraph,
    draft,
    mode = c("whole", "moral")
) {

  mode <- match.arg(mode)

  rubric <- if (mode == "whole") {

    paste0(

      'Verify ALL components against the source: ',
      '(1) event is the main policy development, ',

      '(2) setting is actually supported, ',

      '(3) actor identities/roles match ',
      'the portrayal, ',

      '(4) plot reflects the stated causal claims, ',

      '(5) moral reflects the actual advocated ',
      'response rather than a policy preference ',
      'inferred by the model. ',

      'Check cross-element coherence only AFTER ',
      'checking source support. ',

      'Repair, remove, or set null for ',
      'unsupported elements. ',

      'Do not invent details to produce ',
      'a satisfying narrative. ',

      'An absent villain or moral is acceptable.\n'
    )

  } else {

    paste0(

      'MORAL-SPECIFIC VERIFICATION: ',

      'Check that the draft moral accurately ',
      'states an advocated solution in the ',
      'SOURCE and does not reverse ',
      'the position of any actor. ',

      'If a clear hero and villain are ',
      'explicitly framed, check that the ',
      'moral does not mistakenly adopt ',
      'the criticized position. ',

      'If the source advocates no solution, ',
      'set moral=null. ',

      'Preserve other components unless ',
      'correcting them is essential ',
      'to prevent a source contradiction.\n'
    )
  }

  paste0(

    'You are verifying a draft NPF extraction, ',
    'not generating a new advocacy narrative.\n',

    rubric,

    'Return the FULL corrected JSON object ',
    'using the same schema, even if ',
    'nothing changes.\n',

    npf_schema,

    '\nDRAFT EXTRACTION:\n',

    jsonlite::toJSON(
      draft,
      auto_unbox = TRUE,
      null = "null",
      pretty = TRUE
    ),

    '\nSOURCE PASSAGE:\n"""\n',
    paragraph,
    '\n"""'
  )
}
