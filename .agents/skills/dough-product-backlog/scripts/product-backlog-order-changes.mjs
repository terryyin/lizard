// What changed between two orders of one list, and the order two branches'
// changes to it settle together: the rule product-backlog-combine.mjs asks of
// one value and of one work item, asked of a list's order.

// The entries both orders list, each in the order that lists them. Reading
// only what two orders share is what keeps an item one branch took, added, or
// removed from reading as the other branch reordering a list it never touched.
function sharedPlaces(one, other) {
  const shared = new Set(one.filter((key) => other.includes(key)));
  return [
    one.filter((key) => shared.has(key)),
    other.filter((key) => shared.has(key)),
  ];
}

// Two orderings agree when the entries both of them hold come in the same
// sequence.
export function sameOrder(one, other) {
  const [held, also] = sharedPlaces(one, other);
  return (
    held.length === also.length && held.every((key, at) => key === also[at])
  );
}

// How much of two orders of the same entries already agrees: the most entries
// both of them list in the same relative order.
function agreedLength(one, other) {
  let row = new Array(other.length + 1).fill(0);
  for (const key of one) {
    const previous = row;
    row = [0];
    for (const [at, also] of other.entries()) {
      row.push(
        key === also ? previous[at] + 1 : Math.max(previous[at + 1], row[at]),
      );
    }
  }
  return row[other.length];
}

// The work whose place among the rest changed, read from one list's order in
// two versions. Only the entries both of them list can have a place here to
// have changed, which is what keeps the entries that shifted up behind work a
// branch took or removed from reading as a reprioritization of themselves.
//
// What changed is the smallest account of it: the entries that have to have
// moved for everything else to still stand in the order it stood in. Where
// more than one such account exists the versions do not establish which entry
// moved, so every entry any of those accounts blames is named — inferring one
// of them is exactly the decision this tool leaves to a human.
export function reorderedWork(ancestral, order) {
  const [held, also] = sharedPlaces(ancestral, order);
  const agreed = agreedLength(held, also);
  const without = (sequence, key) => sequence.filter((at) => at !== key);
  return new Set(
    held.filter(
      (key) => agreedLength(without(held, key), without(also, key)) === agreed,
    ),
  );
}

// Two different changes to one order, decided one pair of entries at a time. A
// pair neither branch inverted keeps the ancestor's order and a pair both
// inverted takes theirs. A pair only one branch inverted is that branch's
// priority decision when it moved an entry of the pair the other left alone.
// Otherwise both branches moved the same entry to different places.
//
// Either way out without an order names the entries in dispute: those both
// branches moved, or every moved entry when the pairs together run in a circle
// and so leave no single order.
function mergePairs(ancestor, one, other) {
  const shared = ancestor.filter(
    (key) => one.includes(key) && other.includes(key),
  );
  const moved = [one, other].map((order) => reorderedWork(ancestor, order));
  const before = new Map(shared.map((key) => [key, 0]));
  const disputed = new Set();

  for (const [at, ahead] of shared.entries()) {
    for (const behind of shared.slice(at + 1)) {
      const pair = [ahead, behind];
      const inverted = [one, other].map(
        (order) => order.indexOf(behind) < order.indexOf(ahead),
      );
      if (inverted[0] !== inverted[1]) {
        const [mover, still] = inverted[0] ? moved : [moved[1], moved[0]];
        if (!pair.some((key) => mover.has(key) && !still.has(key))) {
          pair
            .filter((key) => mover.has(key) && still.has(key))
            .forEach((key) => disputed.add(key));
        }
      }
      const later = inverted.includes(true) ? ahead : behind;
      before.set(later, before.get(later) + 1);
    }
  }

  if (disputed.size > 0) {
    return { disputed: shared.filter((key) => disputed.has(key)) };
  }
  // Pairs make one order exactly when no two entries have as many before them.
  if (new Set(before.values()).size < shared.length) {
    return {
      disputed: shared.filter((key) => moved.some((keys) => keys.has(key))),
    };
  }
  return {
    value: [...shared].sort((a, b) => before.get(a) - before.get(b)),
  };
}

// The one rule on a list's order, and then on its pairs when both branches
// changed it differently. This establishes only the relative order of entries
// the versions share; where a newly listed item belongs among the others is a
// priority decision, not an ordering this can infer.
export function mergeOrder(ancestor, one, other) {
  if (sameOrder(one, ancestor)) {
    return { value: other };
  }
  if (sameOrder(other, ancestor)) {
    return { value: one };
  }
  if (sameOrder(one, other)) {
    return { value: one };
  }
  return mergePairs(ancestor, one, other);
}
