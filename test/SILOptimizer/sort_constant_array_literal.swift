// RUN: %target-swift-frontend -primary-file %s -O -module-name=test -emit-sil | %FileCheck %s
// RUN: %target-swift-frontend -primary-file %s -Osize -module-name=test -emit-sil | %FileCheck %s

// REQUIRES: optimized_stdlib

// Check that the array count of an array literal is propagated before the last
// inliner run, so that the inliner can see that the sort-closure takes the
// insertion-sort fast path and the whole merge-sort code is removed.

class Letter {
  let value: String
  init(_ value: String) {
    self.value = value
  }
}

// CHECK-LABEL: sil [noinline] @$s4test11sortLettersyySiF :
// CHECK-NOT:     _minimumMergeRunLength
// CHECK-NOT:     _stableSortImpl
// CHECK:         function_ref {{.*}}_insertionSort
// CHECK-NOT:     _minimumMergeRunLength
// CHECK-NOT:     _stableSortImpl
// CHECK:       } // end sil function '$s4test11sortLettersyySiF'
@inline(never)
public func sortLetters(_ n: Int) {
  for _ in 0..<n {
    var letters = [
      Letter("k"), Letter("a"), Letter("x"), Letter("i"), Letter("f"), Letter("l"),
      Letter("o"), Letter("w"), Letter("h"), Letter("p"), Letter("b"), Letter("u"),
      Letter("n"), Letter("c"), Letter("j"), Letter("t"), Letter("y"), Letter("s"),
      Letter("d"), Letter("v"), Letter("r"), Letter("e"), Letter("q"), Letter("m"),
      Letter("z"), Letter("g")
    ]
    letters.sort { $0.value < $1.value }
    precondition(letters[0].value <= letters[letters.count/2].value)
  }
}
