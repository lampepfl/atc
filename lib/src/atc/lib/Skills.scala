package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 40
// @section Skills

// @api Skill
// @short Reusable skill stored under `.atc/skills/<name>/SKILL.md` with optional companion `files`.
// @full A reusable skill stored under `.atc/skills/<name>/SKILL.md`, with optional
//   companion `files` (relative paths such as `"references/guide.md"` -> text).
//   `readSkill` and `searchSkill` return skills visible to the model; `createSkill`
//   proposes creating or updating a project skill for the user to approve. Set
//   `disableModelInvocation` to restrict a created skill to manual `/<name>` runs.
// @code case class Skill(name: String, description: String, instructions: String, files: Map[String, String] = Map.empty, disableModelInvocation: Boolean = false)
@assumeSafe
case class Skill(name: String, description: String, instructions: String,
                 files: Map[String, String] = Map.empty,
                 disableModelInvocation: Boolean = false)
@assumeSafe
object Skill

@assumeSafe
trait SkillsApi:
  // @api readSkill
  // @short Load a model-visible skill by name (`None` if not found), without `.atc` file access.
  // @full Load an available model-visible skill by name (description, instructions,
  //   companion `files`, and options), without needing file-system access to `.atc`.
  //   Returns `None` when no model-visible skill has that name.
  // @show
  def readSkill(name: String): Option[Skill]
  // @end

  // @api searchSkill
  // @short Search model-visible skills by keywords (empty query returns all).
  // @full Search available model-visible skills by case-insensitive keywords across
  //   name, description, instructions, and companion files. No argument or an empty
  //   query returns all available skills.
  // @code def searchSkill(query: String = ""): List[Skill]
  def searchSkill(): List[Skill]
  def searchSkill(query: String): List[Skill]

  // @api createSkill
  // @modes local, full
  // @short Propose creating or updating a project skill under `.atc/skills/<name>/` for user approval.
  // @full Propose creating or updating a project skill under `.atc/skills/<name>/`.
  //   Always shows the full content or diff to the user for explicit approval (never
  //   session-wide and never granting general `.atc` access), throwing `SecurityException`
  //   if denied or revised. To update an existing skill, load it with `readSkill(name)`
  //   and pass a modified `.copy(...)` (omitting a key from `files` proposes deleting
  //   that companion file); pass long Markdown bodies through `texts`.
  // @code def createSkill(skill: Skill, reason: String = "")(using UserIO^, FileSystem^): String
  def createSkill(skill: Skill)(using UserIO^, FileSystem^): String
  def createSkill(skill: Skill, reason: String)(using UserIO^, FileSystem^): String
