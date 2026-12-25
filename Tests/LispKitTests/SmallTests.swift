//
//  LispKitTests.swift
//  LispKitTests
//
//  Created by Matthias Zenger on 14/01/2016.
//  Copyright © 2016 ObjectHub. All rights reserved.
//
//  Licensed under the Apache License, Version 2.0 (the "License");
//  you may not use this file except in compliance with the License.
//  You may obtain a copy of the License at
//
//      http://www.apache.org/licenses/LICENSE-2.0
//
//  Unless required by applicable law or agreed to in writing, software
//  distributed under the License is distributed on an "AS IS" BASIS,
//  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
//  See the License for the specific language governing permissions and
//  limitations under the License.
//

import XCTest
@testable import LispKit


class SmallTests: LispKitTestCase {
  
  func testPlus() {
    XCTAssertEqual(self.eval("(+ 1 2 3 4)"), self.value("10"))
    assertStackEmpty()
  }
  
  func testCapturesInLetrec() {
    XCTAssertEqual(
      self.eval("(define (foo x) " +
                "  (letrec ((mult (lambda (n) (* n x y))) (y (+ x x))) (+ x y (mult 3))))" +
                "(foo 12)"), self.value("900"))
    assertStackEmpty()
  }

  /// R7RS line continuations in string literals: `\`, optional intraline whitespace, a line
  /// ending, and the next line's leading intraline whitespace are all skipped.
  func testStringLineContinuation() {
    XCTAssertEqual(self.eval("\"abc\\\n   def\""), self.value("\"abcdef\""))
    XCTAssertEqual(self.eval("\"abc\\ \t \n \t def\""), self.value("\"abcdef\""))
    XCTAssertEqual(self.eval("\"abc\\\r\n  def\""), self.value("\"abcdef\""))
    XCTAssertEqual(self.eval("\"abc\\\r  def\""), self.value("\"abcdef\""))
    XCTAssertEqual(self.eval("\"a\\n\\\n   b\""), self.value("\"a\\nb\""))
    XCTAssertEqual(self.eval("\"one \\\n  two \\\n  three\""), self.value("\"one two three\""))
    XCTAssertEqual(self.eval("\"abc\\\n\""), self.value("\"abc\""))
    XCTAssertEqual(self.eval("(string-length \"x\\\n    y\")"), self.value("2"))
    XCTAssertEqual(self.eval("\"abc\\\n\n  def\""), self.value("\"abc\\n  def\""))
    assertStackEmpty()
  }

  /// R7RS string literals and `|...|` symbols may contain raw line endings; CR and CRLF are
  /// read as a single linefeed.
  func testStringRawLineEndings() {
    XCTAssertEqual(self.eval("\"abc\n  def\""), self.value("\"abc\\n  def\""))
    XCTAssertEqual(self.eval("\"abc\r\ndef\""), self.value("\"abc\\ndef\""))
    XCTAssertEqual(self.eval("\"abc\rdef\""), self.value("\"abc\\ndef\""))
    XCTAssertEqual(self.eval("\"\n\n\""), self.value("\"\\n\\n\""))
    XCTAssertEqual(self.eval("(string-length \"a\n\nb\")"), self.value("4"))
    XCTAssertEqual(self.eval("(symbol->string '|a\nb|)"), self.value("\"a\\nb\""))
    XCTAssertEqual(self.eval("(let ((x \"line 1\nline 2\")) (string-length x))"),
                   self.value("13"))
    assertStackEmpty()
  }

  /// An unterminated string literal spanning several lines is reported as malformed.
  func testStringUnterminated() {
    let res = self.eval("(display \"abc\n  def)")
    guard case .error(let err) = res, case .lexical(.malformedStringLiteral) = err.descriptor else {
      XCTFail("expected a malformed string literal error, got \(res)")
      return
    }
  }

  /// Datum comments `#;<datum>` are skipped wherever whitespace is allowed.
  func testDatumComments() {
    let cases: [(String, String)] = [
      ("'(a #;b c)", "(a c)"),
      ("'(a #;b)", "(a)"),
      ("'(#;a)", "()"),
      ("'(#;a b)", "(b)"),
      ("'(a #;b . c)", "(a . c)"),
      ("'(a . #;b c)", "(a . c)"),
      ("'(a . b #;c #;d)", "(a . b)"),
      ("'#(1 #;2 3)", "#(1 3)"),
      ("'#(1 #;2)", "#(1)"),
      ("'#(#;1)", "#()"),
      ("#u8(1 #;2 3)", "#u8(1 3)"),
      ("#u8(1 #;(2 x) 3 #;4)", "#u8(1 3)"),
      ("#u8(#;1)", "#u8()"),
      ("'(a #;#;b c d)", "(a d)"),
      ("'(a #; #; b c)", "(a)"),
      ("'(#;#;#;a b c)", "()"),
      ("'#;a b", "b"),
      ("'(a #;'q #;`(x ,y) b)", "(a b)"),
      ("'(a #;\"s\" #;#(1 2) #;#\\x b)", "(a b)"),
      ("'(a #;#|block|# b c)", "(a c)"),
      ("'(1 #; ; line comment\n 2 3)", "(1 3)"),
      ("(+ 1 #;2 3)", "4"),
      ("#;(foo) 42", "42"),
      ("(list 1 2) #;(list 3)", "(1 2)"),
      ("(list 1 2) #;(list 3) #;(list 4)", "(1 2)"),
      ("(read (open-input-string \"#;a b\"))", "b"),
      ("(read (open-input-string \"(a #;b)\"))", "(a)"),
      ("(let ((p (open-input-string \"#;x 1 #;y 2\"))) (list (read p) (read p)))", "(1 2)"),
      ("(eof-object? (read (open-input-string \"#;a\")))", "#t"),
      ("(eof-object? (read (open-input-string \"#;#;a b\")))", "#t"),
    ]
    for (source, expected) in cases {
      XCTAssertEqual(self.eval(source), self.value(expected), source)
    }
    XCTAssertEqual(self.eval("#;(foo) #;(bar)"), .void)
    assertStackEmpty()
  }

  /// Datum comments must be followed by a datum.
  func testMalformedDatumComments() {
    let cases: [(String, SyntaxError)] = [
      ("'(a #;)", .unexpectedClosingParenthesis),
      ("'(a . #;b)", .unexpectedClosingParenthesis),
      ("'(a #;", .closingParenthesisMissing),
      ("'(a #;b", .closingParenthesisMissing),
      ("'#(a #;", .closingParenthesisMissing),
      ("#u8(1 #;", .closingParenthesisMissing),
      ("#;", .empty),
      ("(+ 1 2) #;", .empty),
    ]
    for (source, expected) in cases {
      let res = self.eval(source)
      guard case .error(let err) = res, case .syntax(let error) = err.descriptor else {
        XCTFail("expected a syntax error for \(source), got \(res)")
        continue
      }
      XCTAssertEqual(error, expected, source)
    }
  }

  /// A backslash followed by whitespace that does not end the line is an illegal escape.
  func testStringIllegalWhitespaceEscape() {
    let res = self.eval("\"abc\\  def\"")
    guard case .error = res else {
      XCTFail("expected an error, got \(res)")
      return
    }
  }

  /// Instructions must not have payloads that need reference counting; copying them would
  /// otherwise slow down the virtual machine considerably.
  func testInstructionsAreTriviallyCopyable() {
    XCTAssertTrue(_isPOD(Instruction.self))
  }

  /// Big numbers in code are stored in the constant pool.
  func testBigNumberLiterals() {
    XCTAssertEqual(
      self.eval("(define (big) (list 123456789012345678901234567890 " +
                "                     -98765432109876543210/12345678901234567891 7/3))" +
                "(big)"),
      self.value("(123456789012345678901234567890 -98765432109876543210/12345678901234567891 7/3)"))
    assertStackEmpty()
  }

  /// Calls of generic arithmetic procedures and of `vector-ref`/`vector-set!` are compiled into
  /// instructions with fast paths.
  func testGenericProceduresAreCompiledIntoInstructions() {
    _ = self.eval("(define (gen x y v) (vector-set! v 0 (vector-ref v (- (* x y) (/ y y)))) " +
                  "  (list (+ x y) (< x y) (> x y) (= x y) (<= x y) (>= x y)))")
    guard case .procedure(let proc) = self.eval("gen"),
          case .closure(_, _, _, let code) = proc.kind else {
      XCTFail("gen is not a closure")
      return
    }
    let instrs = code.instructions.map { instr in instr.description.split(separator: " ")[0] }
    for name in ["num_add", "num_sub", "num_mul", "num_div", "num_lt", "num_gt", "num_eq",
                 "num_lt_eq", "num_gt_eq", "vector_ref", "vector_set"] {
      XCTAssertTrue(instrs.contains(Substring(name)), "missing instruction \(name)")
    }
    XCTAssertEqual(self.eval("(let ((v (vector 0 1 2))) (list (gen 2 1 v) v))"),
                   self.value("((3 #f #t #f #f #t) #(1 1 2))"))
    assertStackEmpty()
  }

  /// Aborting threads while they are blocked on (or just waking up from) a shared queue
  /// reads `EvalThread.waitingOn` concurrently with the threads updating it.
  func testAbortThreadsBlockedOnSharedQueue() {
    XCTAssertEqual(
      self.eval("(import (lispkit thread) (lispkit thread shared-queue)) " +
                "(define (abort-round) " +
                "  (let* ((q (make-shared-queue 50)) " +
                "         (ws (map (lambda (k) " +
                "                    (make-thread " +
                "                      (lambda () " +
                "                        (do ((x (shared-queue-dequeue/wait! q) " +
                "                                (shared-queue-dequeue/wait! q))) " +
                "                            ((not x)))))) " +
                "                  '(1 2 3 4))) " +
                "         (prod (spawn (lambda () " +
                "                        (do ((j 0 (+ j 1))) ((= j 4000)) " +
                "                          (shared-queue-enqueue/wait! q j 0.5)))))) " +
                "    (for-each thread-start! ws) " +
                "    (thread-sleep! 0.002) " +
                "    (for-each thread-terminate! ws) " +
                "    (shared-queue-close! q) " +
                "    (thread-terminate! prod))) " +
                "(do ((i 0 (+ i 1))) ((= i 100)) (abort-round)) " +
                "'done"), self.value("done"))
  }

  /// Starting threads concurrently reads the number of threads, while threads are being
  /// registered and removed.
  func testStartThreadsConcurrently() {
    XCTAssertEqual(
      self.eval("(import (lispkit thread)) " +
                "(define (spawn-round) " +
                "  (let ((spawners " +
                "          (map (lambda (k) " +
                "                 (spawn (lambda () " +
                "                          (do ((j 0 (+ j 1))) ((= j 60)) " +
                "                            (thread-start! (make-thread (lambda () 'x))))))) " +
                "               '(1 2 3 4)))) " +
                "    (for-each thread-join! spawners))) " +
                "(do ((i 0 (+ i 1))) ((= i 100)) (spawn-round)) " +
                "'done"), self.value("done"))
  }

  /// Bootstraps the context the way the context of a REPL is bootstrapped. Without this,
  /// errors thrown by native procedures cannot be caught by Scheme code.
  private func bootstrapContext() {
    do {
      try self.context?.bootstrap()
    } catch {
      preconditionFailure("cannot bootstrap test context: \(error)")
    }
  }

  /// Errors thrown by the virtual machine and by native procedures were raised only after
  /// all frames of the evaluation were gone. A handler that dealt with such an error at the
  /// top level thus ended the evaluation of all expressions that followed. They need to be
  /// evaluated, just like after errors raised by `error` and `raise`.
  func testHandlingThrownErrorsAtTopLevel() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(define log '()) " +
                "(define (note x) (set! log (cons x log))) " +
                "(note (guard (e (#t 'type-error)) (car 5))) " +
                "(note (guard (e (#t 'arity-error)) ((lambda (a) a) 1 2))) " +
                "(note (guard (e (#t 'unbound-variable)) undefined-variable)) " +
                "(note (guard (e (#t 'range-error)) (vector-ref (vector 1 2) 7))) " +
                "(note (guard (e (#t 'error)) (error \"error\"))) " +
                "(note (guard (e (#t 'raise)) (raise 'x))) " +
                "(reverse log)"),
      self.value("(type-error arity-error unbound-variable range-error error raise)"))
    assertStackEmpty()
  }

  /// A handler that deals with an error thrown by the virtual machine at the top level needs
  /// to see the same dynamic environment as before: it runs after the `after` thunks of
  /// `dynamic-wind` that are exited by the handler, and a handler that returns for such an
  /// error leads to a secondary error that the outer handler gets.
  func testHandlingThrownErrorsInDynamicContext() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(define log '()) " +
                "(define (note x) (set! log (cons x log))) " +
                "(guard (e (#t (note 'handler))) " +
                "  (dynamic-wind " +
                "    (lambda () (note 'in)) " +
                "    (lambda () (car 5)) " +
                "    (lambda () (note 'out)))) " +
                "(note (guard (e (#t 'outer)) " +
                "        (with-exception-handler " +
                "          (lambda (e) (note 'inner) 42) " +
                "          (lambda () (+ 1 (car 5)))))) " +
                "(reverse log)"),
      self.value("(in out handler inner outer)"))
    assertStackEmpty()
  }

  /// An error that is not handled at the top level still ends the evaluation. This also holds
  /// for errors that follow a handled error, and for errors in nested evaluations, which are
  /// handled by handlers outside of the nested evaluation.
  func testUncaughtThrownErrorsEndEvaluation() {
    self.bootstrapContext()
    let res = self.eval("(define n 0) " +
                        "(guard (e (#t #f)) (car 5)) " +
                        "(set! n 1) " +
                        "(car 9) " +
                        "(set! n 2)")
    guard case .error(_) = res else {
      XCTFail("uncaught error did not end the evaluation: \(res)")
      return
    }
    assertStackEmpty()
    XCTAssertEqual(self.eval("n"), self.value("1"))
    XCTAssertEqual(
      self.eval("(define m 0) " +
                "(define r (guard (e (#t 'caught)) " +
                "           (eval '(begin (set! m 1) (car 5) (set! m 2)) (interaction-environment)))) " +
                "(list r m)"),
      self.value("(caught 1)"))
    assertStackEmpty()
  }

  /// `exit` ends the evaluation of all expressions that follow it, including the ones
  /// following the expression that calls `exit` in a program. The result of the evaluation
  /// is the value that was passed to `exit`.
  func testExitEndsEvaluation() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(define n 0) (set! n 1) (exit 5) (set! n 2) 'unreachable"), self.value("5"))
    XCTAssertTrue(self.context!.evaluator.exitTriggered)
    assertStackEmpty()
    XCTAssertEqual(self.eval("n"), self.value("1"))
    XCTAssertFalse(self.context!.evaluator.exitTriggered)
    // Without argument, `exit` stands for success
    XCTAssertEqual(self.eval("(define n 0) (begin (set! n 1) (exit) (set! n 2)) (set! n 3)"),
                   .true)
    XCTAssertEqual(self.eval("n"), self.value("1"))
    // Calling `exit` in a procedure or in a handler works as well
    XCTAssertEqual(
      self.eval("(define (stop) (set! n 4) (exit 6) (set! n 5)) " +
                "(guard (e (#t (stop))) (car 'x)) (set! n 7)"), self.value("6"))
    XCTAssertEqual(self.eval("n"), self.value("4"))
    assertStackEmpty()
  }

  /// `exit` runs the `after` procedures of all outstanding calls of `dynamic-wind`.
  func testExitRunsDynamicWindAfterProcedures() {
    XCTAssertEqual(
      self.eval("(define log '()) " +
                "(define (note x) (set! log (cons x log))) " +
                "(dynamic-wind " +
                "  (lambda () (note 'in)) " +
                "  (lambda () (dynamic-wind " +
                "               (lambda () (note 'in2)) " +
                "               (lambda () (exit 3)) " +
                "               (lambda () (note 'out2)))) " +
                "  (lambda () (note 'out))) " +
                "(note 'after)"), self.value("3"))
    XCTAssertEqual(self.eval("(reverse log)"), self.value("(in in2 out2 out)"))
    assertStackEmpty()
  }

  /// The exit status for the argument of `exit` and `emergency-exit` follows R7RS.
  func testExitStatus() {
    XCTAssertEqual(Evaluator.exitStatus(of: nil), 0)
    XCTAssertEqual(Evaluator.exitStatus(of: .true), 0)
    XCTAssertEqual(Evaluator.exitStatus(of: .false), 1)
    XCTAssertEqual(Evaluator.exitStatus(of: .fixnum(0)), 0)
    XCTAssertEqual(Evaluator.exitStatus(of: .fixnum(3)), 3)
    XCTAssertEqual(Evaluator.exitStatus(of: .fixnum(-1)), -1)
    XCTAssertNil(Evaluator.exitStatus(of: self.value("foo")))
    XCTAssertNil(Evaluator.exitStatus(of: .makeString("done")))
    XCTAssertNil(Evaluator.exitStatus(of: .flonum(1.5)))
  }

  /// `exit` terminates the whole program, also if it is called on a thread other than the main
  /// thread: the evaluation of the main thread gets aborted, even if the main thread is
  /// blocked, and the result of the evaluation is the object that was passed to `exit`.
  func testExitOnThreadEndsEvaluation() {
    let start = Date()
    XCTAssertEqual(
      self.eval("(import (lispkit thread)) (define n 0) " +
                "(define t (go (thread-sleep! 0.1) (set! n 1) (exit 7) (set! n 2))) " +
                "(thread-sleep! 20) (set! n 3) 'unreachable"), self.value("7"))
    XCTAssertLessThan(Date().timeIntervalSince(start), 10.0, "main thread was not woken up")
    XCTAssertTrue(self.context!.evaluator.exitTriggered)
    assertStackEmpty()
    XCTAssertEqual(self.eval("n"), self.value("1"))
    // `exit` on a thread runs the `after` procedures of the thread, and it ends a main thread
    // that is joining the thread
    XCTAssertEqual(
      self.eval("(define log '()) " +
                "(define t (go (dynamic-wind " +
                "                (lambda () (set! log (cons 'in log))) " +
                "                (lambda () (exit)) " +
                "                (lambda () (set! log (cons 'out log)))))) " +
                "(thread-join! t) (set! log (cons 'after log))"), .true)
    XCTAssertEqual(self.eval("(reverse log)"), self.value("(in out)"))
    assertStackEmpty()
  }

  /// `shape-contains?` takes both coordinates of the points of a list into account, just like
  /// it does for a single point. For lists of points, it used to ignore the y-coordinates.
  func testShapeContainsListOfPoints() {
    XCTAssertEqual(
      self.eval("(import (lispkit draw)) " +
                "(define square (closed-polygon '((50.0 . 50.0) (300.0 . 50.0) " +
                "                                 (300.0 . 300.0) (50.0 . 300.0)))) " +
                "(define low (closed-polygon '((50.0 . -50.0) (300.0 . -50.0) " +
                "                              (300.0 . 50.0) (50.0 . 50.0)))) " +
                "(define inside '((100.0 . 100.0) (200.0 . 100.0) (200.0 . 200.0) (100.0 . 200.0))) " +
                "(define partly '((100.0 . 100.0) (400.0 . 100.0))) " +
                "(define outside '((400.0 . 400.0) (500.0 . 500.0))) " +
                "(list (shape-contains? square '(100.0 . 100.0)) " +
                "      (shape-contains? square '(100.0 . 400.0)) " +
                "      (shape-contains? square inside) " +
                "      (shape-contains? square partly) " +
                "      (shape-contains? square partly #t) " +
                "      (shape-contains? square outside #t) " +
                "      (shape-contains? low '((100.0 . 200.0))) " +
                "      (shape-contains? low '((100.0 . 0.0))) " +
                "      (shape-contains? square '()))"),
      self.value("(#t #f #t #f #t #f #f #t #t)"))
  }

  /// Argument errors of `cbor->json` name the procedure `cbor->json`. They used to name
  /// `bytevector->json`.
  func testCborToJsonErrors() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(import (lispkit json) (lispkit bytevector)) " +
                "(guard (e (#t (error-object-message e))) (cbor->json (bytevector 1 2) 5))"),
      .makeString("expected argument 2 of function cbor->json to be an integer value " +
                  "within the range [0, 2]; is 5 instead"))
    XCTAssertEqual(
      self.eval("(guard (e (#t (error-object-message e))) (bytevector->json (bytevector 1 2) 5))"),
      .makeString("expected argument 2 of function bytevector->json to be an integer value " +
                  "within the range [0, 2]; is 5 instead"))
  }

  /// Runs `body` on a new thread with a stack of the given size and waits until it is done.
  private func runOnThread(stackSize: Int, _ body: @escaping () -> Void) {
    let done = DispatchSemaphore(value: 0)
    let thread = Thread {
      body()
      done.signal()
    }
    thread.stackSize = stackSize
    thread.start()
    done.wait()
  }

  /// Comparing, hashing, quoting and reading long lists must not recurse on the cdr of the
  /// lists. Releasing a list is still recursive (ARC), which costs about 160 bytes of stack per
  /// element, i.e. about 50 MB for the lists below. Recursing on the cdr costs between 250 and
  /// 1000 bytes per element, which does not fit into the stack of this thread. The thread also
  /// releases the context so that the lists do not get released on the thread of the test.
  func testLongLists() {
    let expected = self.value("(#t #t #t #f #f #f #t #t #t found 300000 300000)")
    var result = Expr.undef
    self.runOnThread(stackSize: 128 * 1024 * 1024) {
      result = self.eval(
        "(import (lispkit hashtable)) " +
        "(let* ((n 300000) " +
        "       (xs (iota n)) " +
        "       (ys (iota n)) " +
        "       (zs (append (iota (- n 1)) (list -1)))) " +
        "  (list (eq? xs ys) (eqv? xs ys) (equal? xs ys) " +
        "        (eq? xs zs) (eqv? xs zs) (equal? xs zs) " +
        "        (= (eq-hash xs) (eq-hash ys)) " +
        "        (= (eqv-hash xs) (eqv-hash ys)) " +
        "        (= (equal-hash xs) (equal-hash ys)) " +
        "        (let ((t (make-equal-hashtable))) " +
        "          (hashtable-set! t xs 'found) " +
        "          (hashtable-ref t ys #f)) " +
        "        (length (eval (list 'quote xs) (environment '(lispkit base)))) " +
        "        (length (read (open-input-string " +
        "                        (call-with-output-string (lambda (p) (write xs p)))))))) ")
      self.context = nil
    }
    XCTAssertEqual(result, expected)
  }

  /// The hash functions feed the same sequence of values into the hasher as when they were
  /// recursive on the cdr: 15 for every pair, followed by the hash of the car, and finally the
  /// hash of the last cdr.
  func testPairHashesAreUnchanged() {
    let list = self.value("(1 2 3)")
    var reference = Hasher()
    for i in Int64(1)...Int64(3) {
      reference.combine(15)
      reference.combine(7)
      reference.combine(i)
    }
    reference.combine(3)
    let hash = reference.finalize()
    XCTAssertEqual(equalHash(list), hash)
    XCTAssertEqual(eqvHash(list), hash)
    XCTAssertEqual(eqHash(list), hash)
    // Improper lists
    var improper = Hasher()
    improper.combine(15)
    improper.combine(7)
    improper.combine(Int64(1))
    improper.combine(7)
    improper.combine(Int64(2))
    let improperHash = improper.finalize()
    XCTAssertEqual(equalHash(self.value("(1 . 2)")), improperHash)
    XCTAssertEqual(eqvHash(self.value("(1 . 2)")), improperHash)
    XCTAssertEqual(eqHash(self.value("(1 . 2)")), improperHash)
  }

  /// Equality of lists that differ in their car, in their length, or in an improper tail.
  func testPairEquality() {
    XCTAssertEqual(
      self.eval("(list (equal? '(1 2 (3 4) 5) '(1 2 (3 4) 5)) " +
                "      (equal? '(1 2 (3 4) 5) '(1 2 (3 5) 5)) " +
                "      (equal? '(1 2 3) '(1 2)) " +
                "      (equal? '(1 2) '(1 2 3)) " +
                "      (equal? '(1 2 . 3) '(1 2 . 3)) " +
                "      (equal? '(1 2 . 3) '(1 2 . 4)) " +
                "      (equal? '(1 2 . 3) '(1 2)) " +
                "      (eqv? '(a (b) c . d) '(a (b) c . d)) " +
                "      (eqv? '(a (b) c . d) '(a (b) c . e)) " +
                "      (eqv? \"ab\" \"ab\") " +
                "      (eqv? '(\"ab\") '(\"ab\")) " +
                "      (equal? '(\"ab\") '(\"ab\")) " +
                "      (eq? '(a b c) '(a b c)) " +
                "      (eq? '(a b c) '(a b d)) " +
                "      (eq? '(a b) '(a b c)))"),
      self.value("(#t #f #f #f #t #f #f #t #f #f #f #t #t #f #f)"))
  }

  /// `Expr.datum` strips syntax nodes and interns symbols along the whole list, including the
  /// last cdr of improper lists.
  func testDatumOfLists() {
    let syntax = Expr.syntax(SourcePosition.unknown,
                             .pair(.fixnum(1),
                                   .syntax(SourcePosition.unknown,
                                           .pair(.syntax(SourcePosition.unknown, .fixnum(2)),
                                                 .syntax(SourcePosition.unknown, .fixnum(3))))))
    XCTAssertEqual(syntax.datum, .pair(.fixnum(1), .pair(.fixnum(2), .fixnum(3))))
    XCTAssertEqual(Expr.null.datum, Expr.null)
    XCTAssertEqual(self.value("(a (b c) . d)").datum, self.value("(a (b c) . d)"))
    // Short and long lists, with and without syntax nodes, proper and improper
    for length in [1, 2, 3, 4, 20, 32, 33, 34, 100, 1000] {
      var plain = Expr.symbol(self.context!.symbols.intern("last"))
      var wrapped = Expr.syntax(SourcePosition.unknown, plain)
      for i in (0..<length).reversed() {
        plain = .pair(.fixnum(Int64(i)), plain)
        wrapped = .pair(.syntax(SourcePosition.unknown, .fixnum(Int64(i))),
                        i % 2 == 0 ? wrapped : .syntax(SourcePosition.unknown, wrapped))
      }
      XCTAssertEqual(plain.datum, plain, "improper list of length \(length)")
      XCTAssertEqual(wrapped.datum, plain, "improper list with syntax nodes of length \(length)")
    }
  }

  /// `string-ref`, `string-length` and friends access the string directly. They used to copy
  /// the whole string on every call, which made loops over strings with non-ASCII characters
  /// quadratic (a loop over 40,000 characters took many seconds).
  func testStringAccess() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(list (string-ref \"hello\" 0) (string-ref \"hello\" 4) " +
                "      (char->integer (string-ref \"h\\xe9;llo\" 1)) " +
                "      (char->integer (string-ref \"a😀b\" 1)) " +
                "      (char->integer (string-ref \"a😀b\" 2)) " +
                "      (string-length \"\") (string-length \"h\\xe9;llo\") " +
                "      (string-length \"a😀b\") (string-length \"a😀b\" #t))"),
      self.value("(#\\h #\\o 233 55357 56832 0 5 4 3)"))
    XCTAssertEqual(
      self.eval("(map (lambda (k) (guard (e (#t 'error)) (string-ref \"abc\" k))) " +
                "     '(-1 3 4 100000))"),
      self.value("(error error error error)"))
    XCTAssertEqual(self.eval("(guard (e (#t 'error)) (string-ref \"\" 0))"), self.value("error"))
    XCTAssertEqual(
      self.eval("(list (string->list \"h\\xe9;llo\") " +
                "      (string->list \"h\\xe9;llo\" 1) " +
                "      (string->list \"h\\xe9;llo\" 1 3) " +
                "      (string->list \"h\\xe9;llo\" 2 2) " +
                "      (string->list \"\") " +
                "      (string->list \"abc\" 3))"),
      self.value("((#\\h #\\é #\\l #\\l #\\o) (#\\é #\\l #\\l #\\o) (#\\é #\\l) () () ())"))
    XCTAssertEqual(
      self.eval("(list (guard (e (#t 'error)) (string->list \"abc\" 4)) " +
                "      (guard (e (#t 'error)) (string->list \"abc\" 2 1)) " +
                "      (guard (e (#t 'error)) (string->list \"abc\" 0 4)))"),
      self.value("(error error error)"))
    XCTAssertEqual(
      self.eval("(list (string-map char-upcase \"h\\xe9;llo\") " +
                "      (string-map (lambda (a b) (if (char<? a b) a b)) \"h\\xe9;llo\" \"xyz\") " +
                "      (let ((acc '())) " +
                "        (string-for-each (lambda (a b) (set! acc (cons (list a b) acc))) " +
                "                         \"h\\xe9;y\" \"xyzw\") " +
                "        (reverse acc)))"),
      self.value("(\"HÉLLO\" \"hyl\" ((#\\h #\\x) (#\\é #\\y) (#\\y #\\z)))"))
    XCTAssertEqual(
      self.eval("(string-for-each (lambda (c) c) \"abc\" \"\") 'done"),
      self.value("done"))
  }

  /// `string-copy!` copies as many characters as fit into the target string.
  func testStringCopyInto() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(define (copy! target at . args) (apply string-copy! target at args) target) " +
                "(list (copy! (make-string 5 #\\-) 1 \"h\\xe9;llo\" 1 3) " +
                "      (copy! (make-string 5 #\\-) 0 \"abc\") " +
                "      (copy! (make-string 3 #\\-) 1 \"abcdef\") " +
                "      (copy! (make-string 3 #\\-) 3 \"abcdef\") " +
                "      (copy! (make-string 3 #\\-) 0 \"abcdef\" 4) " +
                "      (copy! (make-string 3 #\\-) 1 \"\") " +
                "      (copy! (string-copy \"abcde\") 1 \"xyz\" 1 1) " +
                "      (let ((s (string-copy \"abcde\"))) (copy! s 1 s 0 3)) " +
                "      (let ((s (string-copy \"abcde\"))) (copy! s 0 s 2 5)))"),
      self.value("(\"-él--\" \"abc--\" \"-ab\" \"---\" \"ef-\" \"---\" \"abcde\" \"aabce\" \"cdede\")"))
    XCTAssertEqual(
      self.eval("(list (guard (e (#t 'error)) (string-copy! (make-string 3 #\\-) 4 \"abc\")) " +
                "      (guard (e (#t 'error)) (string-copy! (make-string 3 #\\-) 0 \"abc\" 4)) " +
                "      (guard (e (#t 'error)) (string-copy! (make-string 3 #\\-) 0 \"abc\" 2 1)))"),
      self.value("(error error error)"))
  }

  /// `string-pad-left`, `string-pad-right` and `string-pad-center` build their result from the
  /// UTF-16 storage of the argument. Expected values were produced with the previous
  /// implementation (which went through a Swift `String`).
  func testStringPadding() {
    self.bootstrapContext()
    XCTAssertEqual(
      self.eval("(list (string-pad-left \"h\\xe9;llo\" #\\- 8) " +
                "      (string-pad-left \"h\\xe9;llo\" #\\x3bb 7) " +
                "      (string-pad-left \"a😀b\" \"xy\" 6) " +
                "      (string-pad-left \"e\\x301;x\" \"😀z\" 5) " +
                "      (string-pad-left \"\" #\\- 3) " +
                "      (string-pad-left \"abc\" #\\- 3) " +
                "      (string-pad-left \"abcdef\" #\\- 4 #t) " +
                "      (string-pad-left \"abc\" \"\" 5))"),
      self.value("(\"---h\u{e9}llo\" \"\u{3bb}\u{3bb}h\u{e9}llo\" \"xxa😀b\" \"😀😀e\u{301}x\" " +
                 "\"---\" \"abc\" \"cdef\" \"  abc\")"))
    XCTAssertEqual(
      self.eval("(list (string-pad-center \"h\\xe9;llo\" #\\- 8) " +
                "      (string-pad-center \"h\\xe9;llo\" #\\- 9) " +
                "      (string-pad-center \"a😀b\" \"xy\" 8) " +
                "      (string-pad-center \"\\x3bb;\\x3bb;\" #\\x3bb 7) " +
                "      (string-pad-center \"\" #\\- 3) " +
                "      (string-pad-center \"abc\" #\\- 3) " +
                "      (string-pad-center \"abcdef\" #\\- 4 #t) " +
                "      (string-pad-center \"abc\" \"\" 6))"),
      self.value("(\"-h\u{e9}llo--\" \"--h\u{e9}llo--\" \"xxa😀bxx\" " +
                 "\"\u{3bb}\u{3bb}\u{3bb}\u{3bb}\u{3bb}\u{3bb}\u{3bb}\" " +
                 "\"---\" \"abc\" \"abcd\" \" abc  \")"))
    XCTAssertEqual(
      self.eval("(list (string-pad-right \"h\\xe9;llo\" #\\- 8) " +
                "      (string-pad-right \"a😀b\" \"xy\" 6) " +
                "      (string-pad-right \"abcdef\" #\\- 4 #t))"),
      self.value("(\"h\u{e9}llo---\" \"a😀bxx\" \"abcd\")"))
    // The result is a new string; the argument is returned unchanged if it is long enough
    XCTAssertEqual(
      self.eval("(let* ((s (string-copy \"abc\")) " +
                "       (l (string-pad-left s #\\- 5)) " +
                "       (c (string-pad-center s #\\- 6)) " +
                "       (same (string-pad-left s #\\- 2))) " +
                "  (string-set! s 0 #\\z) " +
                "  (string-set! l 4 #\\y) " +
                "  (list s l c (eq? s same)))"),
      self.value("(\"zbc\" \"--aby\" \"-abc--\" #t)"))
  }

  /// Looping over a string with non-ASCII characters needs linear time. Before, each call of
  /// `string-ref` took about 200 microseconds for a string of this size (8 seconds in total).
  func testStringLoopIsLinear() {
    let start = Date()
    XCTAssertEqual(
      self.eval("(let ((s (make-string 40000 #\\x3bb))) " +
                "  (do ((i 0 (+ i 1)) (n 0 (if (char=? (string-ref s i) #\\x3bb) (+ n 1) n))) " +
                "      ((= i (string-length s)) n)))"),
      self.value("40000"))
    XCTAssertEqual(
      self.eval("(let ((s (make-string 40000 #\\x3bb)) (n 0)) " +
                "  (string-for-each (lambda (c) (set! n (+ n 1))) s) n)"),
      self.value("40000"))
    XCTAssertLessThan(Date().timeIntervalSince(start), 2.0)
  }

  /// Hash values differ between processes, and objects compared by identity have different ones
  /// after deserializing them. Moving all entries into wrong buckets simulates that a hash
  /// table was serialized by another process.
  func testDeserializedHashTablesFindKeys() throws {
    let context = self.context!
    func roundTrip(_ table: HashTable) throws -> HashTable {
      table.buckets = Exprs(table.buckets.suffix(1)) + table.buckets.dropLast()
      let data = try Serialization(for: .table(table)).serialize()
      guard case .table(let res) = try Serialization(data: data).deserialize(in: context) else {
        throw RuntimeError.eval(.cannotSerialize, .table(table))
      }
      XCTAssertEqual(res.count, table.count)
      XCTAssertEqual(res.mutable, table.mutable)
      XCTAssertEqual(res.bucketCount, table.bucketCount)
      return res
    }
    let makeKeys: [(Int) -> Expr] = [
      { .makeString("key\($0)") },
      { .fixnum(Int64($0)) },
      { .symbol(context.symbols.intern("key\($0)")) },
      { .vector(Collection(kind: .vector, exprs: [.makeString("key\($0)"), .fixnum(1)])) }
    ]
    for equiv in [HashTable.Equivalence.eq, .eqv, .equal] {
      for makeKey in makeKeys {
        for mutable in [true, false] {
          let table = HashTable(equiv: equiv)
          for i in 0..<20 {
            table.add(key: makeKey(i), mapsTo: .fixnum(Int64(i)))
          }
          let res = try roundTrip(HashTable(copy: table, mutable: mutable))
          XCTAssertEqual(res.mappings.count, 20)
          for (key, value) in res.mappings {
            XCTAssertEqual(res.get(key), .pair(key, value))
          }
          if case .equal = equiv {
            for i in 0..<20 {
              XCTAssertEqual(res.get(makeKey(i)), .pair(makeKey(i), .fixnum(Int64(i))))
            }
          }
        }
      }
    }
    // A hash table that contains itself, and one that is the key of another one
    let cyclic = HashTable(equiv: .equal)
    cyclic.add(key: .makeString("self"), mapsTo: .table(cyclic))
    let cyclicRes = try roundTrip(cyclic)
    if case .some(.pair(_, .table(let value))) = cyclicRes.get(.makeString("self")) {
      XCTAssertTrue(value === cyclicRes)
    } else {
      XCTFail("hash table does not contain itself")
    }
    cyclic.clean()
    cyclicRes.clean()
    let inner = HashTable(equiv: .equal)
    for i in 0..<20 {
      inner.add(key: .makeString("key\(i)"), mapsTo: .fixnum(Int64(i)))
    }
    let outer = HashTable(equiv: .equal)
    outer.add(key: .table(inner), mapsTo: .true)
    let outerRes = try roundTrip(outer)
    let key = try XCTUnwrap(outerRes.keys.first)
    XCTAssertNotNil(outerRes.get(key))
    // Damaged data without buckets
    let empty = HashTable(buckets: [], count: 0, mutable: true, equiv: .equal)
    let data = try Serialization(for: .table(empty)).serialize()
    guard case .table(let emptyRes) = try Serialization(data: data).deserialize(in: context) else {
      return XCTFail("not a hash table")
    }
    XCTAssertNil(emptyRes.get(.makeString("key")))
  }

}
