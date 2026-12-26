(: Factor the first adjacent pair of simple parser alternatives in each rule.
   The pair must share a leading atom. Factor the longest common prefix and
   then the longest nonoverlapping common suffix.

   Example: stmt : expr '=' expr EOF | expr EOF ;
       =>   stmt : expr ( '=' expr )? EOF ;

   Every parser rule is checked; no positional argument is needed.
   Left-recursive rules are skipped so ANTLR4's operator-precedence rewriting
   remains intact. Right recursion is allowed. Alternatives with actions,
   predicates, labels, or groups are skipped. Invoke the query again to
   factor another pair in the same rule.
:)
(: Follow only leading rule references. A call reached after a terminal does
   not make the current rule left recursive. :)
declare function local:reaches-left-self($name, $frontier, $rules, $seen) {
  let $refs := for $current in $frontier
               return $rules[RULE_REF/text() = $current]
                 /ruleBlock/ruleAltList/labeledAlt/alternative
                 /element[1]/atom/ruleref/RULE_REF/text()
  let $unseen := distinct-values(
    for $ref in $refs
    let $target := string($ref)
    where not($target = $seen)
    return $target
  )
  return if ($refs = $name) then true()
         else if (empty($unseen)) then false()
         else local:reaches-left-self($name, $unseen, $rules, ($seen, $unseen))
};

declare function local:common-prefix($left, $right, $index) {
  if ($index > count($left) or $index > count($right)) then $index - 1
  else if (normalize-space(string($left[$index]))
    = normalize-space(string($right[$index])))
  then local:common-prefix($left, $right, $index + 1)
  else $index - 1
};

declare function local:common-suffix($left, $right, $prefix, $count) {
  if ($prefix + $count >= count($left)
    or $prefix + $count >= count($right)) then $count
  else if (normalize-space(string($left[count($left) - $count]))
    = normalize-space(string($right[count($right) - $count])))
  then local:common-suffix($left, $right, $prefix, $count + 1)
  else $count
};

for $rule in //parserRuleSpec
let $rules := //parserRuleSpec
let $name := string($rule/RULE_REF/text())
let $alts := $rule/ruleBlock/ruleAltList/labeledAlt
let $candidates :=
  for $j in 1 to (count($alts) - 1)
  let $left := $alts[$j]
  let $right := $alts[$j + 1]
  let $le := $left/alternative/element
  let $re := $right/alternative/element
  where empty($left/POUND) and empty($right/POUND)
    and count($le) >= 1 and count($re) >= 1
    and count($le) = count($le[atom])
    and count($re) = count($re[atom])
    and normalize-space(string($le[1])) = normalize-space(string($re[1]))
    and not(count($le) = count($re)
      and string-join(for $e in $le return normalize-space(string($e)), ' ')
        = string-join(for $e in $re return normalize-space(string($e)), ' '))
  return $j
let $i := $candidates[1]
where if (exists($i))
  then not(local:reaches-left-self($name, $name, $rules, ($name)))
  else false()
let $left := $alts[$i]
let $right := $alts[$i + 1]
let $le := $left/alternative/element
let $re := $right/alternative/element
let $prefix-count := local:common-prefix($le, $re, 1)
let $suffix-count := local:common-suffix($le, $re, $prefix-count, 0)
let $prefix := string-join(
  for $e in $le[position() <= $prefix-count]
  return normalize-space(string($e)), ' ')
let $suffix := string-join(
  for $e in $le[position() > count($le) - $suffix-count]
  return normalize-space(string($e)), ' ')
let $middle-a := string-join(
  for $e in $le[position() > $prefix-count and position() <= count($le) - $suffix-count]
  return normalize-space(string($e)), ' ')
let $middle-b := string-join(
  for $e in $re[position() > $prefix-count and position() <= count($re) - $suffix-count]
  return normalize-space(string($e)), ' ')
let $group := if ($middle-a = '') then concat('( ', $middle-b, ' )?')
              else if ($middle-b = '') then concat('( ', $middle-a, ' )?')
              else concat('( ', $middle-a, ' | ', $middle-b, ' )')
let $replacement := string-join(($prefix, $group, $suffix)[. != ''], ' ')
return (
  replace value of node $left/alternative with $replacement,
  delete node $right/preceding-sibling::OR[1],
  delete node $right
)
