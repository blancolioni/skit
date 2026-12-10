with Skit.Tests;

procedure Skit_Tests is
   use Skit.Tests;
begin
   Initialize;

   --  if True then
   --     Test ("#eq 0 0", 1);
   --     Test ("#choose 1 3 2", 2);
   --     Test ("eq 0 0 2 3", 2);
   --     return;
   --  end if;

   Test ("K I", "K I");
   Test ("I 23", Skit.To_Object (23));
   Test ("K 42 666", Skit.To_Object (42));
   Test ("S K K 99", Skit.To_Object (99));
   Test ("S K I (K I S) 56", Skit.To_Object (56));

   Test ("+ (I 1) 2",
         Skit.To_Object (3));
   Test ("+ 1 2",
         Skit.To_Object (3));
   Test
     ("\x.x",
      "I");
   Test
     ("(\x.+ x x) 5",
      Skit.To_Object (10));
   Test ("1", Skit.To_Object (1));
   Test ("+ 1 1", Skit.To_Object (2));
   Test ("- 2 1", Skit.To_Object (1));
   Test ("- 1 2", Skit.To_Object (-1));
   Test ("(\x.+ x 40) 2", Skit.To_Object (42));
   Test ("id 10", Skit.To_Object (10));
   Test ("if true 1 2", Skit.To_Object (1));
   Test ("if false 1 2", Skit.To_Object (2));
   Test ("succ 12", 13);
   Test ("zero 1 2 3", 3);
   Test ("zero 0 2 3", 2);
   Test ("eq 0 1 2 3", 3);
   Test ("eq 0 0 2 3", 2);
   Test ("le 1 2 3 4", 3);
   Test ("le 2 2 3 4", 3);
   Test ("le 3 2 3 4", 4);
   Test ("lt 1 2 3 4", 3);
   Test ("lt 2 2 3 4", 4);
   Test ("lt 3 2 3 4", 4);
   Test ("ge 1 2 3 4", 4);
   Test ("ge 2 2 3 4", 3);
   Test ("ge 3 2 3 4", 3);
   Test ("gt 1 2 3 4", 4);
   Test ("gt 17 17 3 4", 4);
   Test ("gt 3 2 3 4", 3);
   Test ("eq 1 2 3 4", 4);
   Test ("eq 2 2 3 4", 3);
   Test ("eq 3 2 3 4", 4);
   Test ("ne 1 2 3 4", 3);
   Test ("ne 2 2 3 4", 4);
   Test ("ne 3 2 3 4", 3);
   Test ("(\x.eq 0 x true 3) 0 2 3", 2);
   Test ("(\x.eq 0 x 2 3) 1", 3);
   Test ("false 1 2", 2);
   Test ("true 1 2", 1);
   Test ("(\x.eq x 0 true false) 0 2 3", 2);
   Test ("true", "K");
   Test ("succ 41", 42);
   Test ("pred 8088", 8087);
   Test ("* 4 (* 3 (* 2 (* 1 1)))", 24);
   Test ("(\x.+ x x)(+ 1 2)", 6);
   Test ("fac 1", 1);
   Test ("gcd 1 1", 1);
   Test ("fac 2", 2);
   Test ("fac 3", 6);
   Test ("fac 5", 120);
   Test ("gcd 35 5", 5);
   Test ("gcd 122 12", 2);
   Test ("putChar 1 1 955", 2);
   Test ("head str", 66);
   Test ("head (tail str)", 67);
   Test ("null nil 1 2", 1);
   Test ("null str 1 2", 2);
   Test ("null (cons 13 14) 1 2", 2);
   Test ("sum (cons 1 (cons 2 (cons 3 nil)))", 6);
   Test ("sum (map (* 2) (cons 1 (cons 2 (cons 3 nil))))", 12);
   Test ("sum (map (putChar 1 1) (cons 65 (cons 66 (cons 67 (cons 10 nil)))))",
         8);
   Test ("sum (fromTo 1 100)", 5050);
   Test ("(\x.+ x x) (+ 4 (trace 5))", 18);
   Test ("seq (+ 1 2) (+ 2 3)", 5);

   --  Regression: seq's strict argument reducing to a bare, wholly
   --  unapplied combinator (the shape a Scott-encoded nullary value such
   --  as unit collapses to).  The under-saturated head used to be pushed
   --  only after Evaluate_Application's main loop exited, too late for the
   --  pending primitive call Eval_Suspension resumes immediately, so
   --  Call_Primitive popped one item short and read past its arguments.

   Test ("seq I (+ 1 2)", 3);

   --  Regression: a strict argument reducing to a partial application that
   --  has arguments, the shape of a Scott-encoded value with fields such
   --  as Just 1.  Its spine stays on Control when the head is too short of
   --  arguments to reduce, and only the bare head used to reach the
   --  primitive: seq handed back something built from its first argument.

   Test ("seq (K 1) (+ 2 3)", 5);
   Test ("seq (C I 1) 7", 7);
   Test ("seq (K 1) K 7 8", 7);
   Test ("+ (seq (K 1) 2) (seq (S K) 3)", 5);
   Test ("seq (+ 1) 9", 9);
   Test ("eq #maxInt" & Skit.Max_Integer'Image & " 1 0", 1);
   Test ("+ 0 #minInt", Skit.Min_Integer);
   Test_Foreign_Objects;
   Test_Foreign_Nested;
   Test_Images;
   Test_Malformed_Images;
   Test_Representation;
   Test_Primitive_Exceptions;
   Test_Limits;
   Test_Timing;
   Test_Install_After_Evaluation;
   Report;
end Skit_Tests;
