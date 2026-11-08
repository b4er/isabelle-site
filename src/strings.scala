/*  Title:      site/src/strings.scala

Null-free string operations: under Explicit Nulls (Isabelle2026) Java's String API gives
String | Null. Where Isabelle/Scala has its own (Word.explode, space_explode, Word.lowercase,
replacing) the code uses those; these cover the rest.
*/

package site

import isabelle._

object Strings {
  def trim(s: String): String = s.trim.nn

  /* String.split by a regex, as a list; limit as in Java: 0 drops trailing empty parts,
     -1 keeps them */
  def split(s: String, regex: String, limit: Int = 0): List[String] =
    s.split(regex, limit).nn.toList.map(_.nn)
}
