(* Tests for sml-editorcore.

   Exercises the piece-table buffer (insert in the middle, delete spanning
   a piece boundary, slice across pieces), the history zipper (undo,
   redo, and branching after undo), the Unicode-aware cursor (multi-byte
   UTF-8, up/down across lines of differing length), mark stability
   under insert/delete, and a 20-edit round-trip. *)

structure EditorCoreTests =
struct
  open Harness
  open EditorCore

  (* Build a UTF-8 byte string from a list of code points, to avoid MLton's
     "extended text constants" restriction on byte escapes > 127 in source. *)
  fun utf8 cps =
      String.implode (List.map Char.chr cps)

  (* ---- Buffer (piece table) ---- *)
  fun runBufferTests () =
    let
      val () = section "piece table"

      val () = checkString "empty toString" ("", toString empty)
      val () = checkInt "empty length" (0, length empty)

      val b0 = fromString "Hello, World!"
      val () = checkString "fromString round-trips"
                   ("Hello, World!", toString b0)
      val () = checkInt "fromString length" (13, length b0)

      (* insert in the middle *)
      val b1 = insert (b0, 7, "beautiful ")
      val () = checkString "insert in middle"
                   ("Hello, beautiful World!", toString b1)

      (* insert at start *)
      val b2 = insert (b0, 0, ">> ")
      val () = checkString "insert at start"
                   (">> Hello, World!", toString b2)

      (* insert at end *)
      val b3 = insert (b0, 13, "!!")
      val () = checkString "insert at end"
                   ("Hello, World!!!", toString b3)

      (* delete spanning a piece boundary: b1 has pieces because we
         inserted in the middle; deleting across that seam exercises
         the multi-piece delete. b1 = "Hello, beautiful World!"
         (23 chars). delete 15 chars at pos 5 removes ", beautiful Wor"
         leaving "Hello" + "ld!" = "Hellold!". *)
      val b4 = delete (b1, 5, 15)
      val () = checkString "delete spanning piece boundary"
                   ("Hellold!", toString b4)

      (* slice across pieces: b1 = "Hello, beautiful World!", slice 14
         chars starting at pos 5 = ", beautiful Wo". *)
      val () = checkString "slice across pieces"
                   (", beautiful Wo", slice (b1, 5, 14))
      val () = checkString "slice at start"
                   ("Hello", slice (b1, 0, 5))
      val () = checkString "slice empty range"
                   ("", slice (b1, 5, 0))

      (* out-of-range insert raises *)
      val () = checkRaises "insert out of range" (fn () => insert (b0, 100, "x"))
      val () = checkRaises "delete out of range" (fn () => delete (b0, 100, 1))
    in
      ()
    end

  (* ---- History (inline list zipper) ---- *)
  fun runHistoryTests () =
    let
      val () = section "history"

      val e1 = InsertEdit {pos = 3, text = "def"}
      val e2 = InsertEdit {pos = 0, text = "xyz"}
      val h0 = push (push (emptyHistory, e1), e2)

      (* undo reverses the last insert *)
      val (u1, h1) = valOf (undo h0)
      val () = checkString "undo returns last edit text"
                   ("xyz", case u1 of InsertEdit {text, ...} => text
                                   | _ => "<wrong>")
      (* redo reapplies *)
      val (_, h2) = valOf (redo h1)
      (* undo again to get back to state after e1 only *)
      val (u2, _) = valOf (undo h2)
      val () = checkString "undo after redo returns same edit"
                   ("xyz", case u2 of InsertEdit {text, ...} => text
                                   | _ => "<wrong>")

      (* branch: new edit after undo clears the redo stack *)
      val (_, h4) = valOf (undo h0)    (* undo e2, future = [e2] *)
      val e3 = InsertEdit {pos = 6, text = "GHI"}
      val h5 = push (h4, e3)             (* should clear future *)
      val () = checkBool "redo after branch is NONE"
                   (true, not (Option.isSome (redo h5)))

      (* undo on empty history *)
      val () = checkBool "undo empty history is NONE"
                   (true, not (Option.isSome (undo emptyHistory)))
      val () = checkBool "redo empty history is NONE"
                   (true, not (Option.isSome (redo emptyHistory)))
    in
      ()
    end

  (* ---- Cursor ---- *)
  fun runCursorTests () =
    let
      val () = section "cursor (grapheme-aware)"

      val b = fromString "abc"
      val c0 = cursor b
      val () = checkInt "cursor starts at 0" (0, cursorPos c0)

      val c1 = moveRight b c0
      val () = checkInt "moveRight by one grapheme" (1, cursorPos c1)
      val c2 = moveRight b c1
      val () = checkInt "moveRight again" (2, cursorPos c2)
      val c3 = moveRight b c2
      val () = checkInt "moveRight to end" (3, cursorPos c3)
      val c4 = moveRight b c3
      val () = checkInt "moveRight past end clamps" (3, cursorPos c4)

      val c5 = moveLeft b c3
      val () = checkInt "moveLeft by one" (2, cursorPos c5)
      val c6 = moveLeft b (moveLeft b c5)
      val () = checkInt "moveLeft to 0" (0, cursorPos c6)
      val c7 = moveLeft b c6
      val () = checkInt "moveLeft at 0 clamps" (0, cursorPos c7)

      val () = section "cursor (multi-byte UTF-8)"

      (* "a<U+00E9>b" where U+00E9 = 0xC3 0xA9 (2 bytes in UTF-8) *)
      val bmb = fromString (utf8 [97, 195, 169, 98])  (* a, 0xC3, 0xA9, b *)
      val cm0 = cursor bmb
      val cm1 = moveRight bmb cm0       (* past 'a' -> 1 *)
      val () = checkInt "right past ASCII 'a'" (1, cursorPos cm1)
      val cm2 = moveRight bmb cm1       (* past U+00E9 -> 3 (skips 2 bytes) *)
      val () = checkInt "right past 2-byte U+00E9" (3, cursorPos cm2)
      val cm3 = moveRight bmb cm2       (* past 'b' -> 4 *)
      val () = checkInt "right past 'b' to end" (4, cursorPos cm3)
      (* move back left should reverse: 3 -> 1 -> 0 *)
      val cm4 = moveLeft bmb cm3
      val () = checkInt "left from end past 'b'" (3, cursorPos cm4)
      val cm5 = moveLeft bmb cm4
      val () = checkInt "left past 2-byte U+00E9" (1, cursorPos cm5)
      val cm6 = moveLeft bmb cm5
      val () = checkInt "left past 'a' to 0" (0, cursorPos cm6)

      val () = section "cursor (up/down across lines)"

      (* Two lines of different length:
         "12345\nabcdefg\n"  -> line 0: "12345" (len 5), line 1: "abcdefg" (len 7)
         Positions: 0..5 on line 0 (5 is the newline), 6..12 on line 1. *)
      val bm = fromString "12345\nabcdefg\n"
      val cdown0 = cursorAt 2    (* column 2 on line 0 *)
      val cdown1 = moveDown bm cdown0
      val () = checkInt "moveDown preserves column 2"
                   (8, cursorPos cdown1)  (* 6 (line1 start) + 2 = 8 *)
      (* down again -- line 2 is empty (past trailing newline) *)
      val cdown2 = moveDown bm cdown1
      val () = checkInt "moveDown to last line clamps to end"
                   (14, cursorPos cdown2)
      (* up from line 1 col 2 back to line 0 col 2 *)
      val cup0 = cursorAt 8
      val cup1 = moveUp bm cup0
      val () = checkInt "moveUp preserves column 2"
                   (2, cursorPos cup1)
      (* moveDown with column beyond target line length clamps to line end.
         From end of line 1 (col 7) up to line 0 (length 5) clamps to 5. *)
      val cline1end = cursorAt 13   (* 6 + 7 = 13, end of "abcdefg" *)
      val cup2 = moveUp bm cline1end
      val () = checkInt "moveUp clamps to shorter line end"
                   (5, cursorPos cup2)

      val () = section "cursor (line start/end)"

      val clstart = cursorAt 8   (* col 2 on line 1 *)
      val clstart0 = moveToLineStart bm clstart
      val () = checkInt "moveToLineStart" (6, cursorPos clstart0)
      val clend0 = moveToLineEnd bm clstart
      val () = checkInt "moveToLineEnd" (13, cursorPos clend0)

      val () = section "cursor (invalid UTF-8)"

      fun right b p = cursorPos (moveRight b (cursorAt p))
      fun left b p = cursorPos (moveLeft b (cursorAt p))
      val badLead = fromString (utf8 [200])
      val () = checkInt "right past a lone lead byte" (1, right badLead 0)
      val () = checkInt "left past a lone lead byte" (0, left badLead 1)
      (* an insert at offset 2 splits the two bytes of U+00E9 *)
      val split = insert (bmb, 2, "x")
      val () = checkIntList "right steps over each byte of a split U+00E9"
                   ([1, 2, 3, 4, 5], List.map (right split) [0, 1, 2, 3, 4])
      val () = checkIntList "left steps over each byte of a split U+00E9"
                   ([4, 3, 2, 1, 0], List.map (left split) [5, 4, 3, 2, 1])
      (* valid text around a bad byte still moves by grapheme:
         e + U+0301, 0xFF, U+00E9 *)
      val mixed = fromString (utf8 [101, 204, 129, 255, 195, 169])
      val () = checkIntList "valid runs keep their graphemes"
                   ([3, 4, 6], List.map (right mixed) [0, 3, 4])
      val () = checkInt "moveDown past a bad byte" (4,
                   cursorPos (moveDown (fromString (utf8 [255, 97, 10, 98, 99]))
                                       (cursorAt 1)))
      (* overlong, surrogate, out-of-range and truncated sequences: every
         byte is its own cluster; the closest valid sequences are not split *)
      fun stops bytes =
          let val b = fromString (utf8 bytes)
              fun go p = if p >= length b then [] else
                           let val q = right b p in q :: go q end
          in go 0 end
      val () = checkIntList "overlong 2-byte" ([1, 2], stops [193, 191])
      val () = checkIntList "smallest 2-byte" ([2], stops [194, 128])
      val () = checkIntList "overlong 3-byte" ([1, 2, 3], stops [224, 159, 191])
      val () = checkIntList "smallest 3-byte" ([3], stops [224, 160, 128])
      val () = checkIntList "surrogate" ([1, 2, 3], stops [237, 160, 128])
      val () = checkIntList "last before the surrogates" ([3], stops [237, 159, 191])
      val () = checkIntList "overlong 4-byte" ([1, 2, 3, 4], stops [240, 143, 191, 191])
      val () = checkIntList "smallest 4-byte" ([4], stops [240, 144, 128, 128])
      val () = checkIntList "U+10FFFF" ([4], stops [244, 143, 191, 191])
      val () = checkIntList "above U+10FFFF" ([1, 2, 3, 4], stops [244, 144, 128, 128])
      val () = checkIntList "truncated 4-byte" ([1, 2, 3], stops [240, 159, 152])

      val () = section "cursor (CRLF lines)"

      (* "ab" CRLF "cdef" CRLF CRLF "gh": lines start at 0, 4, 10, 12 *)
      val crlf = fromString "ab\r\ncdef\r\n\r\ngh"
      fun at f p = cursorPos (f crlf (cursorAt p))
      val () = checkIntList "moveToLineEnd stops before CR LF"
                   ([2, 8, 10, 14], List.map (at moveToLineEnd) [0, 4, 10, 12])
      val () = checkInt "moveToLineEnd from between CR and LF" (2, at moveToLineEnd 3)
      val () = checkIntList "moveToLineStart"
                   ([0, 4, 10, 12], List.map (at moveToLineStart) [2, 8, 10, 14])
      val () = checkInt "moveUp clamps before CR LF" (2, at moveUp 8)
      val () = checkInt "moveDown clamps before CR LF" (10, at moveDown 8)
      val () = checkInt "moveDown from the line end keeps the column" (6, at moveDown 2)
      val () = checkInt "moveDown leaves an empty CRLF line" (12, at moveDown 10)
      val () = checkInt "moveUp onto an empty CRLF line" (10, at moveUp 13)
      val () = checkInt "a CR without LF is line content" (3,
                   cursorPos (moveToLineEnd (fromString "ab\r") (cursorAt 0)))
    in
      ()
    end

  (* ---- Mark stability ---- *)
  fun runMarkTests () =
    let
      val () = section "mark stability"

      val m0 = setMark (emptyMarks, "a", 5)
      val () = checkBool "getMark returns set position"
                   (true, getMark (m0, "a") = SOME 5)
      val () = checkBool "getMark missing returns NONE"
                   (true, getMark (m0, "z") = NONE)

      (* insert before mark shifts it right *)
      val m1 = adjustForInsert (m0, 2, 3)
      val () = checkInt "mark shifts right on insert before"
                   (8, valOf (getMark (m1, "a")))
      (* insert at the mark position shifts it right too (>= semantics) *)
      val m1b = adjustForInsert (m0, 5, 2)
      val () = checkInt "mark shifts right when insert at mark"
                   (7, valOf (getMark (m1b, "a")))
      (* insert after mark leaves it alone *)
      val m2 = adjustForInsert (m0, 7, 4)
      val () = checkInt "mark unchanged on insert after"
                   (5, valOf (getMark (m2, "a")))

      (* delete entirely before mark: shifts left *)
      val m3 = adjustForDelete (m0, 2, 3)
      val () = checkInt "mark shifts left on delete before"
                   (2, valOf (getMark (m3, "a")))
      (* delete entirely after mark: unchanged *)
      val m4 = adjustForDelete (m0, 6, 3)
      val () = checkInt "mark unchanged on delete after"
                   (5, valOf (getMark (m4, "a")))
      (* delete spanning the mark: mark pins to deletion start *)
      val m5 = adjustForDelete (m0, 3, 5)   (* covers position 5 *)
      val () = checkInt "mark pins to delete start when spanned"
                   (3, valOf (getMark (m5, "a")))

      (* removeMark *)
      val m6 = removeMark (m0, "a")
      val () = checkBool "removeMark clears the mark"
                   (true, getMark (m6, "a") = NONE)
    in
      ()
    end

  (* ---- EditorState round-trip ---- *)
  fun runStateTests () =
    let
      val () = section "editor state round-trip"

      val s0 = newState "Hello"
      val () = checkString "newState text" ("Hello", stateText s0)

      (* Apply a sequence of 20 mixed edits, then fully undo and check the
         buffer equals the original. *)
      fun applyN (s, 0) = s
        | applyN (s, n) =
            let
              val s =
                  if n mod 2 = 0
                  then stateInsert (s, n mod (length (stateBuffer s) + 1),
                                    Int.toString n)
                  else
                    let val bl = length (stateBuffer s)
                        val pos = n mod (bl + 1)
                        val delLen = Int.min (1, bl - pos)
                    in
                      if delLen > 0
                      then stateDelete (s, pos, delLen)
                      else stateInsert (s, pos, "X")
                    end
            in
              applyN (s, n - 1)
            end

      val s20 = applyN (s0, 20)
      (* fully undo all 20 edits. Track whether state changed by comparing
         buffer text (the state type is opaque so we can't use =). *)
      fun undoAll s =
          let
            val prevText = stateText s
            val s' = stateUndo s
          in
            if stateText s' = prevText then s
            else undoAll s'
          end
      val sBack = undoAll s20
      val () = checkString "20-edit round-trip restores original"
                   ("Hello", stateText sBack)

      val () = section "editor state undo/redo with marks"

      val sm0 = newState "abcdef"
      val sm1 = {buf = #buf sm0, history = #history sm0,
                 cursor = #cursor sm0,
                 marks = setMark (emptyMarks, "m", 3)} : state
      val sm2 = stateInsert (sm1, 1, "XY")
      (* mark should have shifted from 3 to 5 *)
      val () = checkInt "mark shifts under stateInsert"
                   (5, valOf (getMark (#marks sm2, "m")))
      val () = checkString "stateInsert text"
                   ("aXYbcdef", stateText sm2)
      (* undo should restore mark to 3 and text to "abcdef" *)
      val sm3 = stateUndo sm2
      val () = checkString "stateUndo restores text"
                   ("abcdef", stateText sm3)
      val () = checkInt "stateUndo restores mark"
                   (3, valOf (getMark (#marks sm3, "m")))
      (* redo re-applies *)
      val sm4 = stateRedo sm3
      val () = checkString "stateRedo re-applies edit"
                   ("aXYbcdef", stateText sm4)
      val () = checkInt "stateRedo re-shifts mark"
                   (5, valOf (getMark (#marks sm4, "m")))

      val () = section "editor state undo restores marks and cursor"

      fun withMarks (s : state, ms, pos) =
          {buf = #buf s, history = #history s, cursor = cursorAt pos,
           marks = List.foldl (fn ((n, p), m) => setMark (m, n, p))
                              (#marks s) ms} : state
      fun mark (s : state, n) = valOf (getMark (#marks s, n))
      fun curs s = cursorPos (stateCursor s)
      val sd0 = withMarks (newState "abcdef", [("k", 1), ("m", 3), ("z", 6)], 6)
      val sd1 = stateDelete (sd0, 1, 4)
      val () = checkIntList "delete pins and shifts marks"
                   ([1, 1, 2], List.map (fn n => mark (sd1, n)) ["k", "m", "z"])
      val sd2 = stateUndo sd1
      val () = checkIntList "undo of a delete restores every mark"
                   ([1, 3, 6], List.map (fn n => mark (sd2, n)) ["k", "m", "z"])
      val () = checkInt "undo of a delete restores the cursor" (6, curs sd2)
      val sd3 = stateRedo sd2
      val () = checkIntList "redo of the delete pins them again"
                   ([1, 1, 2], List.map (fn n => mark (sd3, n)) ["k", "m", "z"])
      val () = checkInt "redo of the delete moves the cursor" (1, curs sd3)
      val () = checkIntList "a second undo restores them again"
                   ([1, 3, 6], List.map (fn n => mark (stateUndo sd3, n)) ["k", "m", "z"])
      val () = checkInt "undo of an insert restores the cursor"
                   (6, curs (stateUndo (stateInsert (sd0, 2, "XY"))))
      val sd4 = stateUndo (stateUndo (stateDelete (stateDelete (sd0, 2, 2), 0, 3)))
      val () = checkIntList "two undos restore every mark"
                   ([1, 3, 6], List.map (fn n => mark (sd4, n)) ["k", "m", "z"])
      (* a mark set after the edit is shifted, not lost *)
      val sd5 = stateUndo (withMarks (sd1, [("new", 2), ("m", 0)], 0))
      val () = checkInt "mark set after the edit shifts on undo" (6, mark (sd5, "new"))
      val () = checkInt "mark moved after the edit is kept on undo" (0, mark (sd5, "m"))

      val () = section "editor state edits that change nothing"

      val sn0 = stateUndo (stateInsert (newState "ab", 0, "x"))
      val () = checkString "empty insert keeps the redo branch"
                   ("xab", stateText (stateRedo (stateInsert (sn0, 0, ""))))
      val () = checkString "zero-length delete keeps the redo branch"
                   ("xab", stateText (stateRedo (stateDelete (sn0, 0, 0))))
      val () = checkString "delete at the end keeps the redo branch"
                   ("xab", stateText (stateRedo (stateDelete (sn0, 2, 5))))
      val () = checkString "empty insert adds no undo step"
                   ("ab", stateText (stateUndo
                            (stateInsert (stateInsert (newState "ab", 0, "x"), 1, ""))))
      fun raisesBuffer f = (ignore (f ()); false) handle Buffer _ => true
      val () = checkBool "negative delete length raises Buffer"
                   (true, raisesBuffer (fn () => stateDelete (sn0, 0, ~1)))
      val () = checkBool "empty insert out of range raises Buffer"
                   (true, raisesBuffer (fn () => stateInsert (sn0, 9, "")))
    in
      ()
    end

  fun run () =
    ( runBufferTests ()
    ; runHistoryTests ()
    ; runCursorTests ()
    ; runMarkTests ()
    ; runStateTests () )
end
