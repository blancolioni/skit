with Ada.Command_Line;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Wide_Wide_Text_IO;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;
with Interfaces;

with Ada.Strings.Unbounded;

with Skit.Compiler;
with Skit.Handles;
with Skit.Handles.Images;
with Skit.Parser;

package body Skit.Tests is

   --  A concrete foreign object for the GC test.  It carries N Object children
   --  (relocated on collection via Visit) and records, in the Freed observer
   --  below, that Free ran -- so the test can tell survivors from swept
   --  objects without dereferencing a reclaimed one.

   Freed : array (1 .. 8) of Boolean := [others => False];

   --  Observers for the image round-trip: what the class factory last rebuilt.
   Last_Des_Id          : Natural := 0;
   Last_Des_Child_Count : Natural := 0;
   Last_Des_Child       : Object  := Undefined;

   type Box (N : Natural) is new Foreign_Object_Interface with
      record
         Id       : Positive;
         Children : Object_Array (1 .. N);
      end record;

   overriding function Class_Name (This : Box) return String;

   overriding function Serialize (This : Box)
      return Ada.Streams.Stream_Element_Array;

   overriding procedure Visit
     (This    : in out Box;
      Process : not null access procedure (Child : in out Object));

   overriding procedure Free (This : in out Box);

   overriding function Image (This : Box) return String;

   --  A class factory: rebuild a Box from its serialized Id and its (already
   --  relocated) children, recording what it saw in the observers above.
   function Box_Deserialize
     (Bytes    : Ada.Streams.Stream_Element_Array;
      Children : Object_Array)
      return Foreign_Reference;

   Handle : Skit.Handles.Handle;

   Total, Pass, Fail : Natural := 0;

   procedure Bind (Name : String; Term : Skit.Terms.Term);

   function Resolve
     (Name : String)
      return Skit.Object;

   procedure Put
     (S   : String;
      Max : Natural);

   function Load (Ops : Stack_Operation_Array) return Skit.Terms.Term;

   type Arithmetic_Function is (Add, Sub, Mul, Divide, Modulus, Leq);

   type Arithmetic_Evaluator (Fn : Arithmetic_Function) is
     new Primitive_Evaluator_Interface with
       record
         null;
       end record;

   overriding function Argument_Count
     (This : Arithmetic_Evaluator)
      return Natural
   is (2);

   overriding function Argument_Modes
     (This : Arithmetic_Evaluator)
      return Argument_Mode_Array
   is ([Strict, Strict]);

   overriding function Evaluate
     (This      : Arithmetic_Evaluator;
      User_Data : access User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   type General_Evaluator_Fn is access
     function (Arguments : Object_Array) return Object;

   type Evaluator (Arg_Count : Natural) is
     new Primitive_Evaluator_Interface with
      record
         Modes : Argument_Mode_Array (1 .. Arg_Count);
         Fn    : General_Evaluator_Fn;
      end record;

   overriding function Argument_Count
     (This : Evaluator)
      return Natural
   is (This.Arg_Count);

   overriding function Argument_Modes
     (This : Evaluator)
      return Argument_Mode_Array
   is (This.Modes);

   overriding function Evaluate
     (This      : Evaluator;
      User_Data : access User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   function Evaluate_Eq
     (Arguments : Object_Array)
      return Object
   is (To_Object
       (if Arguments (1) = Arguments (2)
          then 1 else 0));

   function Evaluate_Choose
     (Arguments : Object_Array) return Object
   is (if Arguments (1) = To_Object (0)
       then Arguments (2)
       else Arguments (3));

   function Evaluate_Seq
     (Arguments : Object_Array) return Object
   is (Arguments (2));

   function Evaluate_Fail
     (Arguments : Object_Array) return Object
   is (raise Constraint_Error with "#fail" & Arguments'Length'Image);

   function Evaluate_Putchar
     (Arguments : Object_Array) return Object;

   function Evaluate_Trace
     (Arguments : Object_Array) return Object;

   ----------
   -- Bind --
   ----------

   procedure Bind (Name : String; Term : Skit.Terms.Term) is
   begin
      Skit.Handles.Bind
        (Handle, Name,
         Skit.Handles.Install
           (Handle, Skit.Compiler.Compile (Term),
            Resolve'Access));
   end Bind;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Arithmetic_Evaluator;
      User_Data : access User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
      X : constant Integer := To_Integer (Arguments (1));
      Y : constant Integer := To_Integer (Arguments (2));
      Z : constant Integer :=
            (case This.Fn is
                when Add => X + Y,
                when Sub => X - Y,
                when Mul => X * Y,
                when Divide => X / Y,
                when Modulus => X mod Y,
                when Leq => (if X <= Y then 1 else 0));
   begin
      return To_Object (Z);
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Evaluator;
      User_Data : access User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
   begin
      return This.Fn (Arguments);
   end Evaluate;

   ----------------------
   -- Evaluate_Putchar --
   ----------------------

   function Evaluate_Putchar
     (Arguments : Object_Array)
      return Object
   is
   begin
      Ada.Wide_Wide_Text_IO.Put
        (Wide_Wide_Character'Val (To_Integer (Arguments (3))));
      return To_Object (To_Integer (Arguments (1)) + 1);
   end Evaluate_Putchar;

   --------------------
   -- Evaluate_Trace --
   --------------------

   function Evaluate_Trace
     (Arguments : Object_Array)
      return Object
   is
   begin
      Ada.Text_IO.Put_Line ("trace: " & Handle.Image (Arguments (1)));
      return Arguments (1);
   end Evaluate_Trace;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      Handle :=
        Skit.Handles.New_Handle
          (Core_Size => 16384,
           Writer => Ada.Text_IO.Put'Access);
      Handle.Bind
        ("#eq",
         Handle.Primitive
           (Evaluator'(2, [Strict, Strict], Evaluate_Eq'Access)));

      Handle.Bind
        ("#leq", Handle.Primitive (Arithmetic_Evaluator'(Fn => Leq)));
      Handle.Bind ("#choose",
                   Handle.Primitive
                     (Evaluator'
                        (3, [Strict, Lazy, Lazy],
                         Evaluate_Choose'Access)));

      Handle.Bind ("#fail",
                   Handle.Primitive
                     (Evaluator'(0, [], Evaluate_Fail'Access)));

      Handle.Bind ("#seq",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Lazy],
                         Evaluate_Seq'Access)));

      Handle.Bind ("#add",
                   Handle.Primitive (Arithmetic_Evaluator'(Fn => Add)));
      Handle.Bind ("#sub",
                   Handle.Primitive (Arithmetic_Evaluator'(Fn => Sub)));
      Handle.Bind ("#mul",
                   Handle.Primitive (Arithmetic_Evaluator'(Fn => Mul)));
      Handle.Bind ("#div",
                   Handle.Primitive (Arithmetic_Evaluator'(Fn => Divide)));
      Handle.Bind ("#mod",
                   Handle.Primitive (Arithmetic_Evaluator'(Fn => Modulus)));

      Handle.Bind ("#putchar",
                   Handle.Primitive
                     (Evaluator'
                        (3, [Strict, Strict, Strict],
                         Evaluate_Putchar'Access)));

      Handle.Bind ("#trace",
                   Handle.Primitive
                     (Evaluator'
                        (1, [Strict],
                         Evaluate_Trace'Access)));

      Handle.Bind ("#maxInt", To_Object (Max_Integer));
      Handle.Bind ("#minInt", To_Object (Min_Integer));

      declare
         use Ada.Text_IO;
         File : File_Type;
      begin
         Open (File, In_File, "testlib.skit");
         while not End_Of_File (File) loop
            declare
               Expr   : constant String := Get_Line (File);
               Unused : constant Skit.Terms.Term :=
                          Skit.Parser.Parse (Expr, Bind'Access);
            begin
               pragma Unreferenced (Unused);
            end;
         end loop;
      end;
   end Initialize;

   ----------
   -- Load --
   ----------

   function Load (Ops : Stack_Operation_Array) return Skit.Terms.Term is

      package Term_Lists is
        new Ada.Containers.Doubly_Linked_Lists
          (Skit.Terms.Term, Skit.Terms."=");

      Stack : Term_Lists.List;

      function Pop return Skit.Terms.Term;
      procedure Push (X : Skit.Terms.Term);

      ---------
      -- Pop --
      ---------

      function Pop return Skit.Terms.Term is
      begin
         return T : constant Skit.Terms.Term := Stack.Last_Element do
            Stack.Delete_Last;
         end return;
      end Pop;

      ----------
      -- Push --
      ----------

      procedure Push (X : Skit.Terms.Term) is
      begin
         Stack.Append (X);
      end Push;

   begin
      for Item of Ops loop
         case Item.Op is
            when Push =>
               Push (Item.X);
            when Apply =>
               declare
                  Right : constant Skit.Terms.Term := Pop;
                  Left  : constant Skit.Terms.Term := Pop;
               begin
                  Push (Skit.Terms.Apply (Left, Right));
               end;
            when Lambda =>
               declare
                  Lambda_Body : constant Skit.Terms.Term := Pop;
                  Lambda_Var  : constant Skit.Terms.Term := Pop;
               begin
                  Push
                    (Skit.Terms.Lambda
                       (Skit.Terms.Get_Symbol (Lambda_Var),
                        Lambda_Body));
               end;
         end case;
      end loop;

      return Pop;
   end Load;

   ---------
   -- Put --
   ---------

   procedure Put
     (S   : String;
      Max : Natural)
   is
   begin
      if S'Length > Max then
         Ada.Text_IO.Put (S (S'First .. S'First + Max - 1));
      else
         Ada.Text_IO.Put (S);
      end if;
   end Put;

   ----------
   -- Prim --
   ----------

   function Prim (P : Natural) return Stack_Operation_Type is
   begin
      return Push (Primitive_Function (P));
   end Prim;

   ------------
   -- Report --
   ------------

   procedure Report is
   begin
      Ada.Text_IO.Put_Line
        ("Total tests" & Total'Image
         & "; passed: "
         & Pass'Image
         & "; failed: "
         & Fail'Image);

      Handle.Report;
      Ada.Command_Line.Set_Exit_Status
        (Ada.Command_Line.Exit_Status (Fail));
   end Report;

   -------------
   -- Resolve --
   -------------

   function Resolve
     (Name : String)
      return Skit.Object
   is
      Value : constant Object := Handle.Lookup (Name);
   begin
      if Value = Undefined then
         raise Constraint_Error with
           "undefined: " & Name;
      else
         return Value;
      end if;
   end Resolve;

   ----------
   -- Test --
   ----------

   procedure Test
     (Name       : String;
      Operations : Stack_Operation_Array;
      Expected   : Object)
   is
   begin
      Total := @ + 1;

      declare
         Term : Skit.Terms.Term := Load (Operations);
      begin
         Term := Skit.Compiler.Compile (Term);
         Handle.Install (Term, Resolve'Access);
      end;

      Handle.Evaluate;

      declare
         Result : constant Skit.Object := Handle.Pop;
         Empty  : constant Boolean := Handle.Stack_Empty;
      begin
         Put (Name, 38);

         if Result = Expected and then Empty then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            if Result /= Expected then
               Ada.Text_IO.Put ("expected: ");
               Handle.Write (Expected);
               Ada.Text_IO.Put ("; found: ");
               Handle.Write (Result);
            end if;
            if not Empty then
               Ada.Text_IO.Put (" [stack not empty]");
            end if;
            Ada.Text_IO.New_Line;
         end if;
      end;

   end Test;

   ----------
   -- Test --
   ----------

   procedure Test
     (Source   : String;
      Expected : Object)
   is
      Term : Skit.Terms.Term :=
               Skit.Parser.Parse (Source, Bind'Access);
   begin
      Total := @ + 1;

      Term := Skit.Compiler.Compile (Term);
      Handle.Install (Term, Resolve'Access);

      Handle.Evaluate;

      declare
         Result : constant Skit.Object := Handle.Pop;
         Empty  : constant Boolean := Handle.Stack_Empty;
      begin
         Put (Source, 38);
         Ada.Text_IO.Set_Col (40);

         if Result = Expected and then Empty then
            Ada.Text_IO.Put_Line ("PASS");
            Pass := @ + 1;
         else
            Fail := @ + 1;
            if Result /= Expected then
               Ada.Text_IO.Put ("expected: ");
               Handle.Write (Expected);
               Ada.Text_IO.Put ("; found: ");
               Handle.Write (Result);
            end if;
            if not Empty then
               Ada.Text_IO.Put (" [stack not empty]");
            end if;
            Ada.Text_IO.New_Line;
         end if;
      end;
   exception
      when others =>
         Ada.Text_IO.Put_Line
           ("error evaluting " & Skit.Terms.Image (Term));
         raise;
   end Test;

   ----------
   -- Test --
   ----------

   procedure Test
     (Source   : String;
      Expected : Integer)
   is
   begin
      Test (Source, Skit.To_Object (Expected));
   end Test;

   ----------
   -- Test --
   ----------

   procedure Test
     (Source   : String;
      Expected : String)
   is
      Term : Skit.Terms.Term :=
               Skit.Parser.Parse (Source, Bind'Access);
   begin
      Total := @ + 1;

      Term := Skit.Compiler.Compile (Term);
      Handle.Install (Term, Resolve'Access);

      Handle.Evaluate;

      declare
         Popped : constant Object := Handle.Pop;
         Empty  : constant Boolean := Handle.Stack_Empty;
         Result : constant String := Handle.Image (Popped);
      begin
         Put (Source, 38);
         Ada.Text_IO.Set_Col (40);

         if Result = Expected and then Empty then
            Ada.Text_IO.Put_Line ("PASS");
            Pass := @ + 1;
         else
            Fail := @ + 1;
            if Result /= Expected then
               Ada.Text_IO.Put ("expected: ");
               Ada.Text_IO.Put (Expected);
               Ada.Text_IO.Put ("; found: ");
               Ada.Text_IO.Put (Result);
            end if;
            if not Empty then
               Ada.Text_IO.Put (" [stack not empty]");
            end if;
            Ada.Text_IO.New_Line;
         end if;
      end;

   end Test;

   ----------------
   -- Class_Name --
   ----------------

   overriding function Class_Name (This : Box) return String is
      pragma Unreferenced (This);
   begin
      return "box";
   end Class_Name;

   ---------------
   -- Serialize --
   ---------------

   overriding function Serialize (This : Box)
      return Ada.Streams.Stream_Element_Array
   is
      use Ada.Streams;
      use Interfaces;
      R : Stream_Element_Array (1 .. 4);
      V : Unsigned_32 := Unsigned_32 (This.Id);
   begin
      for I in R'Range loop
         R (I) := Stream_Element (V and 16#FF#);
         V := Shift_Right (V, 8);
      end loop;
      return R;
   end Serialize;

   ---------------------
   -- Box_Deserialize --
   ---------------------

   function Box_Deserialize
     (Bytes    : Ada.Streams.Stream_Element_Array;
      Children : Object_Array)
      return Foreign_Reference
   is
      use Interfaces;
      V : Unsigned_32 := 0;
   begin
      for I in reverse Bytes'Range loop
         V := Shift_Left (V, 8) or Unsigned_32 (Bytes (I));
      end loop;
      Last_Des_Id          := Natural (V);
      Last_Des_Child_Count := Children'Length;
      if Children'Length >= 1 then
         Last_Des_Child := Children (Children'First);
      end if;
      return new Box'(N        => Children'Length,
                      Id       => Positive (V),
                      Children => Children);
   end Box_Deserialize;

   -----------
   -- Visit --
   -----------

   overriding procedure Visit
     (This    : in out Box;
      Process : not null access procedure (Child : in out Object))
   is
   begin
      for I in This.Children'Range loop
         Process (This.Children (I));
      end loop;
   end Visit;

   ----------
   -- Free --
   ----------

   overriding procedure Free (This : in out Box) is
   begin
      Freed (This.Id) := True;
   end Free;

   -----------
   -- Image --
   -----------

   overriding function Image (This : Box) return String is
      pragma Unreferenced (This);
   begin
      return "<box>";
   end Image;

   ---------------------------
   -- Test_Foreign_Objects --
   ---------------------------

   procedure Test_Foreign_Objects is

      H : constant Skit.Handles.Handle :=
            Skit.Handles.New_Handle (Core_Size => 1024);

      function No_Resolve (Name : String) return Object;

      procedure Check (Name : String; Cond : Boolean);

      ----------------
      -- No_Resolve --
      ----------------

      function No_Resolve (Name : String) return Object is
         pragma Unreferenced (Name);
      begin
         return Undefined;
      end No_Resolve;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      function Cell (Left, Right : Skit.Terms.Term) return Object;

      ----------
      -- Cell --
      ----------

      function Cell (Left, Right : Skit.Terms.Term) return Object is
      begin
         return H.Install
           (Skit.Compiler.Compile (Skit.Terms.Apply (Left, Right)),
            No_Resolve'Access);
      end Cell;

      --  Child of box 1: an App (42, 43) cell reachable only through the box,
      --  so it survives a collection only if Visit forwards it.
      Cc   : constant Object :=
               Cell (Skit.Terms.Const (42), Skit.Terms.Const (43));

      B1 : constant Foreign_Reference :=
             new Box'(N => 1, Id => 1, Children => [Cc]);
      B2 : constant Foreign_Reference :=
             new Box'(N => 0, Id => 2, Children => []);
      B3 : constant Foreign_Reference :=
             new Box'(N => 0, Id => 3, Children => []);

      Obj1 : constant Object := H.Bind_Object (B1);
      Obj2 : constant Object := H.Bind_Object (B2);
      Obj3 : constant Object := H.Bind_Object (B3);
   begin
      --  Keep box 1 alive through a live cell (found by live-cell discovery)
      --  and box 3 through a bare environment root (found by root marking).
      --  Box 2 is left unreferenced; it must be swept.
      H.Bind
        ("keep1",
         Cell (Skit.Terms.Primitive (Obj1), Skit.Terms.Const (0)));
      H.Bind ("keep3", Obj3);

      H.Unpin (Obj1);
      H.Unpin (Obj2);
      H.Unpin (Obj3);

      --  Seed the stack, then churn allocations to force several collections.
      H.Install (Skit.Compiler.Compile (Skit.Terms.Const (0)),
                 No_Resolve'Access);
      for I in 1 .. 4000 loop
         H.Push (To_Object (I));
         declare
            Discard : constant Object := H.Pop;
            pragma Unreferenced (Discard);
         begin
            null;
         end;
      end loop;

      Check ("foreign: unreachable box swept", Freed (2));
      Check ("foreign: box kept via live cell", not Freed (1));
      Check ("foreign: box kept via bare root", not Freed (3));

      declare
         Child : constant Object := Box (B1.all).Children (1);
      begin
         Check
           ("foreign: child forwarded",
            Is_Application (Child)
            and then H.Left (Child) = To_Object (42)
            and then H.Right (Child) = To_Object (43));
      end;

      declare
         B4   : constant Foreign_Reference :=
                  new Box'(N => 0, Id => 4, Children => []);
         Obj4 : constant Object := H.Bind_Object (B4);
      begin
         Check ("foreign: swept slot reused", Obj4 = Obj2);
      end;

      H.Free_Foreign_Objects;
      Check ("foreign: shutdown frees survivors",
             Freed (1) and then Freed (3) and then Freed (4));
   end Test_Foreign_Objects;

   -------------------------
   -- Test_Foreign_Nested --
   -------------------------

   procedure Test_Foreign_Nested is

      function No_Resolve (Name : String) return Object;

      procedure Check (Name : String; Cond : Boolean);

      procedure Churn (H : Skit.Handles.Handle);

      H : constant Skit.Handles.Handle :=
            Skit.Handles.New_Handle (Core_Size => 1024);

      ----------------
      -- No_Resolve --
      ----------------

      function No_Resolve (Name : String) return Object is
         pragma Unreferenced (Name);
      begin
         return Undefined;
      end No_Resolve;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      -----------
      -- Churn --
      -----------

      --  Allocate and discard until several collections have run.
      procedure Churn (H : Skit.Handles.Handle) is
      begin
         H.Install
           (Skit.Compiler.Compile (Skit.Terms.Const (0)), No_Resolve'Access);
         for I in 1 .. 4000 loop
            H.Push (To_Object (I));
            declare
               Discard : constant Object := H.Pop;
               pragma Unreferenced (Discard);
            begin
               null;
            end;
         end loop;
      end Churn;

      --  Inner box, reachable only through the outer box's child cell.
      Inner    : constant Foreign_Reference :=
                   new Box'(N => 0, Id => 5, Children => []);
      Obj_Inner : constant Object := H.Bind_Object (Inner);

      --  A cell App (Obj_Inner, 0) held as the outer box's child.
      Child : constant Object :=
                H.Install
                  (Skit.Compiler.Compile
                     (Skit.Terms.Apply
                        (Skit.Terms.Primitive (Obj_Inner),
                         Skit.Terms.Const (0))),
                   No_Resolve'Access);

      Outer     : constant Foreign_Reference :=
                    new Box'(N => 1, Id => 6, Children => [Child]);
      Obj_Outer : constant Object := H.Bind_Object (Outer);
   begin
      --  Keep the outer box via a bare root; the inner box is reachable only
      --  through the outer box's child cell, so only the discovery fixpoint
      --  (a later round, after the child is forwarded) can find it.
      H.Bind ("outer", Obj_Outer);
      H.Unpin (Obj_Outer);
      H.Unpin (Obj_Inner);

      Churn (H);
      Check ("foreign nested: outer survives", not Freed (6));
      Check ("foreign nested: inner survives via nesting", not Freed (5));

      --  Drop the outer box; both must now be collected.
      H.Bind ("outer", To_Object (0));
      Churn (H);
      Check ("foreign nested: outer collected when dropped", Freed (6));
      Check ("foreign nested: inner collected transitively", Freed (5));
   end Test_Foreign_Nested;

   -----------------
   -- Test_Images --
   -----------------

   procedure Test_Images is
      use Ada.Strings.Unbounded;
      package Img renames Skit.Handles.Images;
      package T renames Skit.Terms;

      Path : constant String := "test_image.skix";

      function No_Resolve (Name : String) return Object;

      procedure Check (Name : String; Cond : Boolean);

      function New_Machine return Skit.Handles.Handle
      is (Skit.Handles.New_Handle (Core_Size => 1024));

      function U (S : String) return Unbounded_String
        renames To_Unbounded_String;

      ----------------
      -- No_Resolve --
      ----------------

      function No_Resolve (Name : String) return Object is
         pragma Unreferenced (Name);
      begin
         return Undefined;
      end No_Resolve;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

   begin
      --  Structure: K 42 99 == App (App (K, 42), 99).  Two nested cells, an
      --  integer at each level and a combinator at the bottom.
      declare
         Hw   : constant Skit.Handles.Handle := New_Machine;
         Hr   : constant Skit.Handles.Handle := New_Machine;
         Root : constant Object :=
                  Hw.Install
                    (Skit.Compiler.Compile
                       (T.Apply
                          (T.Apply (T.Combinator (Skit.K), T.Const (42)),
                           T.Const (99))),
                     No_Resolve'Access);
      begin
         Hw.Bind ("root", Root);
         Img.Write (Hw, Path, [1 => U ("root")]);
         Img.Read (Hr, Path);
         declare
            RB    : constant Object := Hr.Lookup ("root");
            Inner : constant Object :=
                      (if Is_Application (RB) then Hr.Left (RB)
                       else Undefined);
         begin
            Check ("image: export is an application", Is_Application (RB));
            Check ("image: outer right leaf preserved",
                   Is_Application (RB)
                   and then Hr.Right (RB) = To_Object (99));
            Check ("image: inner node is an application",
                   Is_Application (Inner));
            Check ("image: combinator preserved",
                   Is_Application (Inner) and then Hr.Left (Inner) = Skit.K);
            Check ("image: inner int leaf preserved",
                   Is_Application (Inner)
                   and then Hr.Right (Inner) = To_Object (42));
         end;
      end;

      --  Semantic round-trip: S K K 42 reduces to 42 after a reload into a
      --  fresh machine.
      declare
         Hw : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;

         function From_Reader (Name : String) return Object
         is (Hr.Lookup (Name));

         Root : constant Object :=
                  Hw.Install
                    (Skit.Compiler.Compile
                       (T.Apply
                          (T.Apply
                             (T.Apply (T.Combinator (Skit.S),
                                       T.Combinator (Skit.K)),
                              T.Combinator (Skit.K)),
                           T.Const (42))),
                     No_Resolve'Access);
      begin
         Hw.Bind ("f", Root);
         Img.Write (Hw, Path, [1 => U ("f")]);
         Img.Read (Hr, Path);
         Hr.Install
           (Skit.Compiler.Compile (T.Symbol ("f")), From_Reader'Access);
         Hr.Evaluate;
         Check ("image: evaluates to same value after round-trip",
                Hr.Pop = To_Object (42));
      end;

      --  Cyclic graph: Y K evaluates to a single self-referential cell
      --  App (K, self); the writer must break the cycle and the reader must
      --  re-tie the self reference.
      declare
         Hw : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;
      begin
         Hw.Install
           (Skit.Compiler.Compile
              (T.Apply (T.Combinator (Skit.Y), T.Combinator (Skit.K))),
            No_Resolve'Access);
         Hw.Evaluate;
         Hw.Bind ("cyc", Hw.Pop);
         Img.Write (Hw, Path, [1 => U ("cyc")]);
         Img.Read (Hr, Path);
         declare
            --  Y K evaluates to  W = App (K, X),  X = App (K, X):  X is a
            --  self-referential cell (Right (X) = X).  The writer must break
            --  that self-loop and the reader must re-tie it, so following
            --  Right into X and again stays at X.
            CB : constant Object := Hr.Lookup ("cyc");
            X  : constant Object :=
                   (if Is_Application (CB) then Hr.Right (CB) else Undefined);
         begin
            Check ("image: self-referential cell preserved",
                   Is_Application (CB)
                   and then Hr.Left (CB) = Skit.K
                   and then Is_Application (X)
                   and then Hr.Left (X) = Skit.K
                   and then Hr.Right (X) = X);
         end;
      end;

      --  Several exports, including bare (non-application) immediates.
      declare
         Hw : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;
      begin
         Hw.Bind ("n", To_Object (7));
         Hw.Bind ("c", Skit.K);
         Img.Write (Hw, Path, [U ("n"), U ("c")]);
         Img.Read (Hr, Path);
         Check ("image: bare integer export", Hr.Lookup ("n") = To_Object (7));
         Check ("image: bare combinator export", Hr.Lookup ("c") = Skit.K);
      end;

      --  Negative integer and float leaves.
      declare
         Hw   : constant Skit.Handles.Handle := New_Machine;
         Hr   : constant Skit.Handles.Handle := New_Machine;
         Root : constant Object :=
                  Hw.Install
                    (Skit.Compiler.Compile
                       (T.Apply
                          (T.Apply (T.Combinator (Skit.K), T.Const (-5)),
                           T.Const (Long_Float'(0.5)))),
                     No_Resolve'Access);
      begin
         Hw.Bind ("g", Root);
         Img.Write (Hw, Path, [1 => U ("g")]);
         Img.Read (Hr, Path);
         declare
            GB : constant Object := Hr.Lookup ("g");
         begin
            Check ("image: negative int leaf",
                   Is_Application (GB)
                   and then Is_Application (Hr.Left (GB))
                   and then Hr.Right (Hr.Left (GB)) = To_Object (-5));
            Check ("image: float leaf",
                   Is_Application (GB)
                   and then Hr.Right (GB) = To_Object (Long_Float'(0.5)));
         end;
      end;

      --  Every kind of float: signed zeros, extremes, infinities and a
      --  NaN come back as the same word.
      declare
         use Interfaces;

         pragma Validity_Checks (Off);  --  for the infinities and the NaN

         function From_Bits is
           new Ada.Unchecked_Conversion (Unsigned_64, Long_Float);

         Hw     : constant Skit.Handles.Handle := New_Machine;
         Hr     : constant Skit.Handles.Handle := New_Machine;
         Floats : constant Object_Array :=
                    [To_Object (Long_Float'(-0.0)),
                     To_Object (Long_Float'(0.1)),
                     To_Object (Long_Float (Float'First)),
                     To_Object (Long_Float'(2.0 ** (-140))),
                     To_Object (From_Bits (16#7FF0_0000_0000_0000#)),
                     To_Object (From_Bits (16#FFF0_0000_0000_0000#)),
                     To_Object (From_Bits (16#7FF8_0000_0000_0000#))];
         Names  : constant array (Floats'Range) of Character := "abcdefg";
         Images : constant array (5 .. 7) of
                    Ada.Strings.Unbounded.Unbounded_String :=
                      [U ("Infinity"), U ("-Infinity"), U ("NaN")];

         pragma Validity_Checks (On);
      begin
         for J in Floats'Range loop
            Hw.Bind ([Names (J)], Floats (J));
         end loop;
         Img.Write (Hw, Path, [for Name of Names => U ([Name])]);
         Img.Read (Hr, Path);
         for J in Floats'Range loop
            Check ("image: float" & J'Image & " round-trips",
                   Is_Float (Floats (J))
                   and then Hr.Lookup ([Names (J)]) = Floats (J));
         end loop;
         for J in Images'Range loop
            Check ("image of " & Ada.Strings.Unbounded.To_String (Images (J)),
                   Ada.Strings.Unbounded."="
                     (Images (J), Hw.Image (Floats (J))));
         end loop;
      end;

      --  Errors: an unknown export, and an object the MVP cannot serialize.
      declare
         Hw     : constant Skit.Handles.Handle := New_Machine;
         Caught : Boolean := False;
      begin
         begin
            Img.Write (Hw, Path, [1 => U ("does-not-exist")]);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: unknown export rejected", Caught);
      end;

      declare
         Hw     : constant Skit.Handles.Handle := New_Machine;
         Caught : Boolean := False;
      begin
         Hw.Bind ("p", Hw.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         begin
            Img.Write (Hw, Path, [1 => U ("p")]);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: bare primitive export rejected", Caught);
      end;

      --  Named imports: a graph referencing the primitive #add serializes with
      --  the primitive as a by-name import, and re-links to a *different*
      --  machine's #add on load (the build-specific opcode never crosses).
      declare
         Hw   : constant Skit.Handles.Handle := New_Machine;
         Hr   : constant Skit.Handles.Handle := New_Machine;
         Hbad : constant Skit.Handles.Handle := New_Machine;

         function From_Writer (Name : String) return Object
         is (Hw.Lookup (Name));
         function From_Reader (Name : String) return Object
         is (Hr.Lookup (Name));

         Caught : Boolean := False;
      begin
         Hw.Bind ("#add", Hw.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Hw.Bind
           ("sum",
            Hw.Install
              (Skit.Compiler.Compile
                 (T.Apply
                    (T.Apply (T.Symbol ("#add"), T.Const (2)),
                     T.Const (3))),
               From_Writer'Access));
         Img.Write (Hw, Path, [1 => U ("sum")]);

         --  Reader that provides its own #add: the import must resolve to it.
         Hr.Bind ("#add", Hr.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Img.Read (Hr, Path);
         Hr.Install
           (Skit.Compiler.Compile (T.Symbol ("sum")), From_Reader'Access);
         Hr.Evaluate;
         Check ("image: named import re-links and evaluates",
                Hr.Pop = To_Object (5));

         --  Reader lacking #add: the import cannot resolve.
         begin
            Img.Read (Hbad, Path);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: unresolved import rejected", Caught);
      end;

      --  Symbol atoms: a graph carrying an (unresolved) symbol re-interns the
      --  symbol by name into the reader -- its object is the reader's own
      --  symbol for that name, not the writer's.
      declare
         Hw : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;

         --  Resolve leaves references as symbols rather than values.
         function As_Symbol (Name : String) return Object
         is (Hw.Intern_Symbol (Name));

         Root : constant Object :=
                  Hw.Install
                    (Skit.Compiler.Compile
                       (T.Apply (T.Symbol ("foo"), T.Const (1))),
                     As_Symbol'Access);
      begin
         Hw.Bind ("g", Root);
         Img.Write (Hw, Path, [1 => U ("g")]);
         Img.Read (Hr, Path);
         declare
            GB : constant Object := Hr.Lookup ("g");
         begin
            Check ("image: symbol re-interned by name",
                   Is_Application (GB)
                   and then Is_Symbol (Hr.Left (GB))
                   and then Hr.Left (GB) = Hr.Intern_Symbol ("foo")
                   and then Hr.Right (GB) = To_Object (1));
         end;
      end;

      --  Foreign objects: a Box (carrying an Id and a child cell) serializes
      --  via its class + bytes + child vector, and is rebuilt on load by the
      --  factory registered for its class.
      declare
         Hw   : constant Skit.Handles.Handle := New_Machine;
         Hr   : constant Skit.Handles.Handle := New_Machine;
         Hbad : constant Skit.Handles.Handle := New_Machine;

         Child : constant Object :=
                   Hw.Install
                     (Skit.Compiler.Compile
                        (T.Apply (T.Combinator (Skit.K), T.Const (5))),
                      No_Resolve'Access);
         Bw    : constant Foreign_Reference :=
                   new Box'(N => 1, Id => 77, Children => [Child]);
         Obj_B : constant Object := Hw.Bind_Object (Bw);

         Caught : Boolean := False;
      begin
         Hw.Bind ("b", Obj_B);
         Img.Write (Hw, Path, [1 => U ("b")]);

         Hr.Register_Object_Class ("box", Box_Deserialize'Access);
         Last_Des_Id          := 0;
         Last_Des_Child_Count := 0;
         Last_Des_Child       := Undefined;
         Img.Read (Hr, Path);

         Check ("image: foreign object rebuilt",
                Is_Foreign_Object (Hr.Lookup ("b")));
         Check ("image: foreign bytes round-trip", Last_Des_Id = 77);
         Check ("image: foreign child count", Last_Des_Child_Count = 1);
         Check ("image: foreign child relocated",
                Is_Application (Last_Des_Child)
                and then Hr.Left (Last_Des_Child) = Skit.K
                and then Hr.Right (Last_Des_Child) = To_Object (5));

         --  Reader without the class factory: cannot rebuild.
         begin
            Img.Read (Hbad, Path);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: unregistered foreign class rejected", Caught);
      end;

      --  Annotations: opaque per-export bytes (e.g. Leander's inferred type)
      --  round-trip verbatim, keyed by export name; an export with none is
      --  simply absent from the section -- the handler is never called for
      --  it.
      declare
         use type Ada.Streams.Stream_Element;
         use type Ada.Streams.Stream_Element_Offset;

         Hw : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;

         N_Annotation : constant Ada.Streams.Stream_Element_Array (1 .. 3) :=
                          [16#01#, 16#02#, 16#03#];
         No_Annotation : constant Ada.Streams.Stream_Element_Array (1 .. 0) :=
                            [];

         function Annotation_For (Name : String)
           return Ada.Streams.Stream_Element_Array
         is (if Name = "n" then N_Annotation else No_Annotation);

         Seen_N      : Boolean := False;
         Seen_M      : Boolean := False;
         N_Bytes_Len : Natural := 0;
         N_Byte_1    : Ada.Streams.Stream_Element := 0;
         N_Byte_2    : Ada.Streams.Stream_Element := 0;
         N_Byte_3    : Ada.Streams.Stream_Element := 0;

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Annotation --
         -------------------

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
         begin
            if Export_Name = "n" then
               Seen_N := True;
               N_Bytes_Len := Bytes'Length;
               if Bytes'Length = 3 then
                  N_Byte_1 := Bytes (Bytes'First);
                  N_Byte_2 := Bytes (Bytes'First + 1);
                  N_Byte_3 := Bytes (Bytes'First + 2);
               end if;
            elsif Export_Name = "m" then
               Seen_M := True;
            end if;
         end On_Annotation;

      begin
         Hw.Bind ("n", To_Object (7));
         Hw.Bind ("m", To_Object (8));
         Img.Write
           (Hw, Path, [U ("n"), U ("m")],
            Annotation_Of => Annotation_For'Access);
         Img.Read (Hr, Path, Annotation => On_Annotation'Access);
         Check ("image: annotation delivered for annotated export", Seen_N);
         Check ("image: annotation bytes round-trip",
                N_Bytes_Len = 3
                and then N_Byte_1 = 16#01#
                and then N_Byte_2 = 16#02#
                and then N_Byte_3 = 16#03#);
         Check ("image: no annotation call for un-annotated export",
                not Seen_M);

         --  Reading without a handler at all must not raise or otherwise
         --  choke on a present Annotations section.
         declare
            Hr2 : constant Skit.Handles.Handle := New_Machine;
         begin
            Img.Read (Hr2, Path);
            Check ("image: annotation section ignorable without a handler",
                   Hr2.Lookup ("n") = To_Object (7));
         end;

         --  Read_Annotations hands over the same records without loading
         --  anything.
         Seen_N := False;
         Seen_M := False;
         N_Bytes_Len := 0;
         Img.Read_Annotations (Path, On_Annotation'Access);
         Check ("image: annotations read alone",
                Seen_N
                and then N_Bytes_Len = 3
                and then N_Byte_1 = 16#01#
                and then N_Byte_2 = 16#02#
                and then N_Byte_3 = 16#03#
                and then not Seen_M);
      end;

      --  Checksum: a single flipped byte in the body is detected on load.
      declare
         Hw     : constant Skit.Handles.Handle := New_Machine;
         Hr     : constant Skit.Handles.Handle := New_Machine;
         Caught : Boolean := False;
      begin
         Hw.Bind ("n", To_Object (7));
         Img.Write (Hw, Path, [1 => U ("n")]);
         declare
            use type Ada.Streams.Stream_Element;
            use type Ada.Streams.Stream_Element_Offset;
            package SIO renames Ada.Streams.Stream_IO;
            F : SIO.File_Type;
         begin
            SIO.Open (F, SIO.In_File, Path);
            declare
               Len  : constant SIO.Count := SIO.Size (F);
               D    : Ada.Streams.Stream_Element_Array
                        (1 .. Ada.Streams.Stream_Element_Offset (Len));
               Last : Ada.Streams.Stream_Element_Offset;
               Mid  : constant Ada.Streams.Stream_Element_Offset :=
                        1 + D'Length / 2;
            begin
               SIO.Read (F, D, Last);
               SIO.Close (F);
               D (Mid) := D (Mid) xor 16#FF#;
               SIO.Create (F, SIO.Out_File, Path);
               SIO.Write (F, D);
               SIO.Close (F);
            end;
         end;
         begin
            Img.Read (Hr, Path);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: corrupted image rejected by checksum", Caught);

         Caught := False;
         declare
            procedure Ignore
              (Export_Name : String;
               Bytes       : Ada.Streams.Stream_Element_Array) is null;
         begin
            Img.Read_Annotations (Path, Ignore'Access);
         exception
            when Img.Image_Error => Caught := True;
         end;
         Check ("image: corrupt annotations rejected", Caught);
      end;

      --  Fingerprint: over export names.  Same names -> same fingerprint even
      --  with different contents; different names -> different fingerprint.
      declare
         use type Interfaces.Unsigned_32;

         H1 : constant Skit.Handles.Handle := New_Machine;
         H2 : constant Skit.Handles.Handle := New_Machine;
         H3 : constant Skit.Handles.Handle := New_Machine;
         Fp_AB, Fp_AB2, Fp_AC : Interfaces.Unsigned_32;
      begin
         H1.Bind ("a", To_Object (1));
         H1.Bind ("b", To_Object (2));
         Img.Write (H1, Path, [U ("a"), U ("b")]);
         Fp_AB := Img.Fingerprint (Path);

         H2.Bind ("a", To_Object (99));   --  same names, different values
         H2.Bind ("b", To_Object (100));
         Img.Write (H2, Path, [U ("a"), U ("b")]);
         Fp_AB2 := Img.Fingerprint (Path);

         H3.Bind ("a", To_Object (1));
         H3.Bind ("c", To_Object (2));    --  different export name
         Img.Write (H3, Path, [U ("a"), U ("c")]);
         Fp_AC := Img.Fingerprint (Path);

         Check ("image: fingerprint stable across contents", Fp_AB = Fp_AB2);
         Check ("image: fingerprint changes with exports", Fp_AB /= Fp_AC);
      end;

      --  Fingerprint: also covers annotation bytes -- same names and values
      --  but different annotation bytes must still change the fingerprint
      --  (ADR 0002's resolved "Interface fingerprint contents" question).
      declare
         use type Interfaces.Unsigned_32;

         H1 : constant Skit.Handles.Handle := New_Machine;
         H2 : constant Skit.Handles.Handle := New_Machine;
         H3 : constant Skit.Handles.Handle := New_Machine;

         Bytes_1 : constant Ada.Streams.Stream_Element_Array (1 .. 1) :=
                     [16#01#];
         Bytes_2 : constant Ada.Streams.Stream_Element_Array (1 .. 1) :=
                     [16#02#];

         function Ann_1 (Name : String)
           return Ada.Streams.Stream_Element_Array
         is (if Name = "a" then Bytes_1
             else raise Program_Error);

         function Ann_2 (Name : String)
           return Ada.Streams.Stream_Element_Array
         is (if Name = "a" then Bytes_2
             else raise Program_Error);

         Fp_None, Fp_1, Fp_2 : Interfaces.Unsigned_32;
      begin
         H1.Bind ("a", To_Object (1));
         H2.Bind ("a", To_Object (1));
         H3.Bind ("a", To_Object (1));

         Img.Write (H1, Path, [1 => U ("a")]);
         Fp_None := Img.Fingerprint (Path);

         Img.Write (H2, Path, [1 => U ("a")], Annotation_Of => Ann_1'Access);
         Fp_1 := Img.Fingerprint (Path);

         Img.Write (H3, Path, [1 => U ("a")], Annotation_Of => Ann_2'Access);
         Fp_2 := Img.Fingerprint (Path);

         Check ("image: fingerprint changes when an annotation is added",
                Fp_None /= Fp_1);
         Check ("image: fingerprint changes when annotation bytes differ",
                Fp_1 /= Fp_2);
      end;

      --  Cells another image holds: a cell bound under a name Is_Import
      --  accepts is imported by that name, not copied, unless it is an
      --  export's own root.
      declare
         Hw : constant Skit.Handles.Handle := New_Machine;

         function From_W (Name : String) return Object is (Hw.Lookup (Name));

         function Is_Lib (Name : String) return Boolean
         is (Name'Length > 4
             and then Name (Name'First .. Name'First + 3) = "lib.");

         function Has
           (Names : Img.Name_Array;
            Name  : String)
            return Boolean
         is (for some N of Names => To_String (N) = Name);
      begin
         Hw.Bind ("plus", Hw.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Hw.Bind
           ("lib.k42",
            Hw.Install
              (Skit.Compiler.Compile
                 (T.Apply (T.Combinator (Skit.K), T.Const (42))),
               From_W'Access));
         Hw.Bind
           ("use",
            Hw.Install
              (Skit.Compiler.Compile
                 (T.Apply
                    (T.Apply (T.Symbol ("plus"), T.Symbol ("lib.k42")),
                     T.Const (7))),
               From_W'Access));
         Img.Write (Hw, Path, [1 => U ("use")], Is_Import => Is_Lib'Access);

         declare
            Names : constant Img.Name_Array := Img.Import_Names (Path);
         begin
            Check ("import: names the imported cell",
                   Has (Names, "lib.k42"));
            Check ("import: and the primitive, each once",
                   Has (Names, "plus") and then Names'Length = 2);
         end;

         declare
            Hr : constant Skit.Handles.Handle := New_Machine;
         begin
            Hr.Bind ("plus", Hr.Primitive (Arithmetic_Evaluator'(Fn => Add)));
            Hr.Bind
              ("lib.k42",
               Hr.Install
                 (Skit.Compiler.Compile
                    (T.Apply (T.Combinator (Skit.K), T.Const (99))),
                  No_Resolve'Access));
            Img.Read (Hr, Path);
            declare
               Use_G : constant Object := Hr.Lookup ("use");
            begin
               Check ("import: linked to the reader's cell, not copied",
                      Is_Application (Use_G)
                      and then Is_Application (Hr.Left (Use_G))
                      and then Hr.Right (Hr.Left (Use_G))
                                 = Hr.Lookup ("lib.k42"));
            end;
         end;

         declare
            Hr     : constant Skit.Handles.Handle := New_Machine;
            Caught : Boolean := False;
         begin
            Hr.Bind ("plus", Hr.Primitive (Arithmetic_Evaluator'(Fn => Add)));
            begin
               Img.Read (Hr, Path);
            exception
               when Img.Image_Error =>
                  Caught := True;
            end;
            Check ("import: unbound when read is rejected", Caught);
         end;

         --  An export's own root is written, whatever it is bound as, and
         --  a slot holding it refers to the copy.
         Img.Write (Hw, Path, [U ("lib.k42"), U ("use")],
                    Is_Import => Is_Lib'Access);
         declare
            Names   : constant Img.Name_Array := Img.Import_Names (Path);
            Exports : constant Img.Name_Array := Img.Export_Names (Path);
            Hr      : constant Skit.Handles.Handle := New_Machine;
         begin
            Check ("import: not an export's own root",
                   not Has (Names, "lib.k42"));
            Check ("export names: what the image exports",
                   Exports'Length = 2
                   and then Has (Exports, "lib.k42")
                   and then Has (Exports, "use"));
            Hr.Bind ("plus", Hr.Primitive (Arithmetic_Evaluator'(Fn => Add)));
            Img.Read (Hr, Path);
            Check ("import: a slot refers to the written root",
                   Hr.Right (Hr.Left (Hr.Lookup ("use")))
                     = Hr.Lookup ("lib.k42")
                   and then Hr.Right (Hr.Lookup ("lib.k42"))
                              = To_Object (42));
         end;
      end;

      --  Sibling resolution: an import prefers a co-loaded module's export
      --  over the standing environment.
      declare
         Ha : constant Skit.Handles.Handle := New_Machine;
         Hb : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;
         Path_A : constant String := "test_a.skix";
         Path_B : constant String := "test_b.skix";

         function From_A (Name : String) return Object is (Ha.Lookup (Name));
      begin
         --  Module A imports "shared"; module B exports "shared" as K 42.
         Ha.Bind ("shared", Ha.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Ha.Bind
           ("use",
            Ha.Install
              (Skit.Compiler.Compile
                 (T.Apply (T.Symbol ("shared"), T.Const (7))),
               From_A'Access));
         Img.Write (Ha, Path_A, [1 => U ("use")]);

         Hb.Bind
           ("shared",
            Hb.Install
              (Skit.Compiler.Compile
                 (T.Apply (T.Combinator (Skit.K), T.Const (42))),
               From_A'Access));
         Img.Write (Hb, Path_B, [1 => U ("shared")]);

         --  The environment already binds "shared" -- the sibling must win.
         Hr.Bind ("shared", To_Object (999));
         Img.Read (Hr, Img.Name_Array'[U (Path_A), U (Path_B)]);

         declare
            Use_G  : constant Object := Hr.Lookup ("use");
            Shared : constant Object := Hr.Lookup ("shared");
         begin
            Check ("sibling: import bound to sibling export",
                   Is_Application (Use_G)
                   and then Hr.Left (Use_G) = Shared);
            Check ("sibling: sibling export wins over environment",
                   Is_Application (Shared)
                   and then Hr.Left (Shared) = Skit.K
                   and then Hr.Right (Shared) = To_Object (42));
         end;

         if Ada.Directories.Exists (Path_A) then
            Ada.Directories.Delete_File (Path_A);
         end if;
         if Ada.Directories.Exists (Path_B) then
            Ada.Directories.Delete_File (Path_B);
         end if;
      end;

      --  Mutual references: A imports B, B imports A.  Only the two-pass load
      --  can link them -- every export is registered before any import.
      declare
         Ha : constant Skit.Handles.Handle := New_Machine;
         Hb : constant Skit.Handles.Handle := New_Machine;
         Hr : constant Skit.Handles.Handle := New_Machine;
         Path_A : constant String := "test_a.skix";
         Path_B : constant String := "test_b.skix";

         function From_A (Name : String) return Object is (Ha.Lookup (Name));
         function From_B (Name : String) return Object is (Hb.Lookup (Name));
      begin
         Ha.Bind ("b", Ha.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Ha.Bind
           ("a",
            Ha.Install
              (Skit.Compiler.Compile
                 (T.Apply (T.Symbol ("b"), T.Const (1))),
               From_A'Access));
         Img.Write (Ha, Path_A, [1 => U ("a")]);

         Hb.Bind ("a", Hb.Primitive (Arithmetic_Evaluator'(Fn => Add)));
         Hb.Bind
           ("b",
            Hb.Install
              (Skit.Compiler.Compile
                 (T.Apply (T.Symbol ("a"), T.Const (2))),
               From_B'Access));
         Img.Write (Hb, Path_B, [1 => U ("b")]);

         Img.Read (Hr, Img.Name_Array'[U (Path_A), U (Path_B)]);

         declare
            Ga : constant Object := Hr.Lookup ("a");
            Gb : constant Object := Hr.Lookup ("b");
         begin
            Check ("sibling: mutual import a -> b",
                   Is_Application (Ga)
                   and then Hr.Left (Ga) = Gb
                   and then Hr.Right (Ga) = To_Object (1));
            Check ("sibling: mutual import b -> a",
                   Is_Application (Gb)
                   and then Hr.Left (Gb) = Ga
                   and then Hr.Right (Gb) = To_Object (2));
         end;

         if Ada.Directories.Exists (Path_A) then
            Ada.Directories.Delete_File (Path_A);
         end if;
         if Ada.Directories.Exists (Path_B) then
            Ada.Directories.Delete_File (Path_B);
         end if;
      end;

      if Ada.Directories.Exists (Path) then
         Ada.Directories.Delete_File (Path);
      end if;
   end Test_Images;

   -----------------
   -- Test_Limits --
   -----------------

   procedure Test_Limits is

      type Outcome is (Value, Steps, Memory, Other);

      Result : Object := Nil;

      procedure Check (Name : String; Cond : Boolean);

      function Run (Source : String) return Outcome;
      --  Evaluate Source on Handle, with an object beneath it on the
      --  stack, and say how it ended. Its value, if it has one, is in
      --  Result. Fails the check if the object beneath isn't left as the
      --  only thing on the stack.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      ---------
      -- Run --
      ---------

      function Run (Source : String) return Outcome is
         Below  : constant Object := To_Object (7);
         Ending : Outcome;
      begin
         Result := Nil;
         Handle.Push (Below);
         begin
            Handle.Install
              (Skit.Compiler.Compile
                 (Skit.Parser.Parse (Source, Bind'Access)),
               Resolve'Access);
            Handle.Evaluate;
            Result := Handle.Pop;
            Ending := Value;
         exception
            when Step_Limit_Exceeded =>
               Ending := Steps;
            when Memory_Exhausted =>
               Ending := Memory;
            when others =>
               Ending := Other;
         end;

         Check ("  stack as before",
                not Handle.Stack_Empty
                and then Handle.Pop = Below
                and then Handle.Stack_Empty);
         while not Handle.Stack_Empty loop
            declare
               Discard : constant Object := Handle.Pop;
            begin
               null;
            end;
         end loop;
         return Ending;
      end Run;

   begin

      --  Y I rewrites one cell in place for ever: it never allocates, so
      --  only the step limit stops it.

      Handle.Set_Step_Limit (1000);
      Check ("steps: Y I", Run ("Y I") = Steps);
      Check ("  took the limit, and one more",
             Handle.Steps_Taken = 1001);
      Check ("  then + 1 1", Run ("+ 1 1") = Value
             and then Result = To_Object (2));
      Check ("  counted", Handle.Steps_Taken in 1 .. 1000);
      Check ("steps: count 5000", Run ("count 5000") = Steps);
      Handle.Set_Step_Limit (0);
      Check ("no limit: count 5000",
             Run ("count 5000") = Value
             and then Result = To_Object (0));
      Check ("  took more than 1000", Handle.Steps_Taken > 1000);

      --  The right fold keeps a pending call per element live: a long
      --  list fills the core, and a short one fits.

      Check ("memory: sum (fromTo 1 2000)",
             Run ("sum (fromTo 1 2000)") = Memory);
      Check ("  then sum (fromTo 1 100)",
             Run ("sum (fromTo 1 100)") = Value
             and then Result = To_Object (5050));

      --  Counting down needs little live, but allocates more than the
      --  core holds, so it collects: asking for most of the core to stay
      --  free fails it at the first collection.

      Handle.Set_Minimum_Free (95);
      Check ("minimum 95%: count 5000",
             Run ("count 5000") = Memory);
      Check ("  then + 1 1", Run ("+ 1 1") = Value
             and then Result = To_Object (2));
      Handle.Set_Minimum_Free (0);
      Check ("minimum 0%: count 5000",
             Run ("count 5000") = Value
             and then Result = To_Object (0));

      --  A global defined with Y keeps nothing from one call to the next
      --  (#48), so counting from 1000 takes ten times the steps of
      --  counting from 100, however often either has run. With a Y that
      --  copied itself, the second took about a hundred times as many.

      declare
         Hundred  : Step_Count := 0;
         Thousand : Step_Count := 0;
         Counted  : Boolean := True;
      begin
         for Round in 1 .. 3 loop
            Counted := Counted and then Run ("count 100") = Value;
            Hundred := Handle.Steps_Taken;
            Counted := Counted and then Run ("count 1000") = Value;
            Thousand := Handle.Steps_Taken;
         end loop;
         Check ("Y: steps grow with the depth",
                Counted
                and then Thousand < 11 * Hundred
                and then Thousand > 9 * Hundred);
      end;
   end Test_Limits;

   -----------------
   -- Test_Timing --
   -----------------

   procedure Test_Timing is

      procedure Check (Name : String; Cond : Boolean);

      procedure Run (Source : String);
      --  Evaluate Source on Handle and drop its value.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      ---------
      -- Run --
      ---------

      procedure Run (Source : String) is
      begin
         Handle.Install
           (Skit.Compiler.Compile
              (Skit.Parser.Parse (Source, Bind'Access)),
            Resolve'Access);
         Handle.Evaluate;
         declare
            Discard : constant Object := Handle.Pop;
         begin
            null;
         end;
      end Run;

      Evaluation : constant Duration := Handle.Evaluation_Time;
      Collection : constant Duration := Handle.Collection_Time;

   begin

      --  Counting down allocates more than the core holds (see
      --  Test_Limits), so it collects too: the collection time that it
      --  adds with timing on shows that.

      Run ("count 5000");
      Check ("timing off: no evaluation time",
             Handle.Evaluation_Time = Evaluation);
      Check ("  no collection time",
             Handle.Collection_Time = Collection);

      Handle.Set_Timing (True);
      Run ("count 5000");
      Check ("timing on: evaluation time",
             Handle.Evaluation_Time > Evaluation);
      Check ("  collection time",
             Handle.Collection_Time > Collection);
      Handle.Set_Timing (False);
   end Test_Timing;

   ---------------------------
   -- Test_Malformed_Images --
   ---------------------------

   procedure Test_Malformed_Images is
      use type Ada.Streams.Stream_Element;
      use type Ada.Streams.Stream_Element_Array;
      use type Ada.Streams.Stream_Element_Offset;
      use type Interfaces.Unsigned_32;
      package Img renames Skit.Handles.Images;
      package SIO renames Ada.Streams.Stream_IO;
      package T renames Skit.Terms;

      subtype Offset is Ada.Streams.Stream_Element_Offset;
      subtype Bytes is Ada.Streams.Stream_Element_Array;

      Path : constant String := "test_malformed.skix";

      --  From module-image-format.md: the section directory starts at
      --  offset 20, after the 18-byte header and the u16 section count, and
      --  each entry is a u16 kind, a u64 offset and a u64 length.
      Section_Count_At : constant := 18;
      Directory_At     : constant := 20;
      Entry_Size       : constant := 18;
      Section_Pool     : constant := 0;
      Section_Cells    : constant := 1;
      Section_Exports  : constant := 2;

      procedure Check (Name : String; Cond : Boolean);

      function No_Resolve (Name : String) return Object;

      procedure Write_Base_Image;
      --  Write a small valid image to Path: one export, an application.

      function Load return Bytes;
      --  The bytes of Path, indexed from 0 like offsets in the image.

      procedure Save (D : in out Bytes);
      --  Recompute the checksum in D's 6-byte trailer, then write D to Path.

      function Get_U32 (D : Bytes; At_Offset : Offset)
        return Interfaces.Unsigned_32;

      procedure Put_U32
        (D         : in out Bytes;
         At_Offset : Offset;
         X         : Interfaces.Unsigned_32);

      function Directory_Entry (D : Bytes; Kind : Natural) return Offset;
      --  Where D's section directory entry for Kind starts.

      function Section (D : Bytes; Kind : Natural) return Offset;
      --  The offset D's section directory records for Kind.

      procedure Expect_Image_Error (Name : String);
      --  Read Path. Passes only if that raises Image_Error, and for some
      --  reason other than the checksum: a checksum failure would mean
      --  Save got it wrong, and the damage was never looked at.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      ---------------------
      -- Directory_Entry --
      ---------------------

      function Directory_Entry (D : Bytes; Kind : Natural) return Offset is
         Count : constant Natural :=
                   Natural (D (Section_Count_At))
                   + 256 * Natural (D (Section_Count_At + 1));
      begin
         for J in 0 .. Count - 1 loop
            declare
               E : constant Offset := Directory_At + Offset (J) * Entry_Size;
            begin
               if Natural (D (E)) + 256 * Natural (D (E + 1)) = Kind then
                  return E;
               end if;
            end;
         end loop;
         raise Program_Error with "no section of kind" & Kind'Image;
      end Directory_Entry;

      ------------------------
      -- Expect_Image_Error --
      ------------------------

      procedure Expect_Image_Error (Name : String) is
         Hr     : constant Skit.Handles.Handle :=
                    Skit.Handles.New_Handle (Core_Size => 1024);
         Result : Boolean := False;
      begin
         begin
            Img.Read (Hr, Path);
            Ada.Text_IO.Put_Line ("  " & Name & ": no exception");
         exception
            when E : Img.Image_Error =>
               Result := Ada.Exceptions.Exception_Message (E)
                           /= "checksum mismatch";
               if not Result then
                  Ada.Text_IO.Put_Line ("  " & Name & ": checksum mismatch");
               end if;
            when E : others =>
               Ada.Text_IO.Put_Line
                 ("  " & Name & ": raised "
                  & Ada.Exceptions.Exception_Name (E));
         end;
         Check (Name, Result);
      end Expect_Image_Error;

      -------------
      -- Get_U32 --
      -------------

      function Get_U32 (D : Bytes; At_Offset : Offset)
        return Interfaces.Unsigned_32
      is
         R : Interfaces.Unsigned_32 := 0;
      begin
         for I in reverse 0 .. 3 loop
            R := R * 256 + Interfaces.Unsigned_32 (D (At_Offset + Offset (I)));
         end loop;
         return R;
      end Get_U32;

      ----------
      -- Load --
      ----------

      function Load return Bytes is
         F : SIO.File_Type;
      begin
         SIO.Open (F, SIO.In_File, Path);
         declare
            D    : Bytes (0 .. Offset (SIO.Size (F)) - 1);
            Last : Offset;
         begin
            SIO.Read (F, D, Last);
            SIO.Close (F);
            return D;
         end;
      end Load;

      ----------------
      -- No_Resolve --
      ----------------

      function No_Resolve (Name : String) return Object is
         pragma Unreferenced (Name);
      begin
         return Undefined;
      end No_Resolve;

      -------------
      -- Put_U32 --
      -------------

      procedure Put_U32
        (D         : in out Bytes;
         At_Offset : Offset;
         X         : Interfaces.Unsigned_32)
      is
         V : Interfaces.Unsigned_32 := X;
      begin
         for I in 0 .. 3 loop
            D (At_Offset + Offset (I)) :=
              Ada.Streams.Stream_Element (V mod 256);
            V := V / 256;
         end loop;
      end Put_U32;

      ----------
      -- Save --
      ----------

      procedure Save (D : in out Bytes) is
         Sum : Interfaces.Unsigned_32 := 16#811C_9DC5#;
         F   : SIO.File_Type;
      begin
         for I in D'First .. D'Last - 6 loop
            Sum := (Sum xor Interfaces.Unsigned_32 (D (I))) * 16#0100_0193#;
         end loop;
         Put_U32 (D, D'Last - 3, Sum);
         SIO.Create (F, SIO.Out_File, Path);
         SIO.Write (F, D);
         SIO.Close (F);
      end Save;

      -------------
      -- Section --
      -------------

      function Section (D : Bytes; Kind : Natural) return Offset is
      begin
         return Offset (Get_U32 (D, Directory_Entry (D, Kind) + 2));
      end Section;

      ----------------------
      -- Write_Base_Image --
      ----------------------

      procedure Write_Base_Image is
         Hw   : constant Skit.Handles.Handle :=
                  Skit.Handles.New_Handle (Core_Size => 1024);
         Root : constant Object :=
                  Hw.Install
                    (Skit.Compiler.Compile
                       (T.Apply
                          (T.Apply (T.Combinator (Skit.K), T.Const (42)),
                           T.Const (99))),
                     No_Resolve'Access);
      begin
         Hw.Bind ("root", Root);
         Img.Write
           (Hw, Path,
            [1 => Ada.Strings.Unbounded.To_Unbounded_String ("root")]);
      end Write_Base_Image;

   begin
      --  The control: re-checksummed but otherwise untouched, the image
      --  loads. Without it, every case below could be passing on a wrong
      --  checksum.
      Write_Base_Image;
      declare
         D      : Bytes := Load;
         Hr     : constant Skit.Handles.Handle :=
                    Skit.Handles.New_Handle (Core_Size => 1024);
         Loaded : Boolean := True;
      begin
         Save (D);
         begin
            Img.Read (Hr, Path);
         exception
            when others => Loaded := False;
         end;
         Check ("malformed: control image still loads", Loaded);
      end;

      --  Truncated: the header and part of the directory, then the trailer.
      Write_Base_Image;
      declare
         D   : constant Bytes := Load;
         Cut : Bytes := D (D'First .. D'First + 59) & D (D'Last - 5 .. D'Last);
      begin
         Save (Cut);
      end;
      Expect_Image_Error ("malformed: truncated image");

      --  A section offset far past the end of the image.
      Write_Base_Image;
      declare
         D : Bytes := Load;
      begin
         Put_U32 (D, Directory_Entry (D, Section_Cells) + 2, 16#FFFF_FFF0#);
         Save (D);
      end;
      Expect_Image_Error ("malformed: section offset past the end");

      --  The export's name claims 65535 bytes. Its nameref, the u32 after
      --  the export count, is an offset into the pool, where the name's u16
      --  length is.
      Write_Base_Image;
      declare
         D    : Bytes := Load;
         Name : constant Offset :=
                  Section (D, Section_Pool)
                  + Offset (Get_U32 (D, Section (D, Section_Exports) + 4));
      begin
         D (Name) := 16#FF#;
         D (Name + 1) := 16#FF#;
         Save (D);
      end;
      Expect_Image_Error ("malformed: name running past the end");

      --  The export is an application whose cell index is past the cells.
      --  Exports: a u32 count, then nameref u32, object kind u8, index u32.
      Write_Base_Image;
      declare
         D   : Bytes := Load;
         Exp : constant Offset := Section (D, Section_Exports);
      begin
         Check ("malformed: base export is an application", D (Exp + 8) = 0);
         Put_U32 (D, Exp + 9, 999);
         Save (D);
      end;
      Expect_Image_Error ("malformed: object index past the cells");

      --  A cell count far larger than the image could hold.
      Write_Base_Image;
      declare
         D : Bytes := Load;
      begin
         Put_U32 (D, Section (D, Section_Cells), 16#7FFF_FFF0#);
         Save (D);
      end;
      Expect_Image_Error ("malformed: enormous cell count");

      --  A cell count beyond Natural'Last.
      Write_Base_Image;
      declare
         D : Bytes := Load;
      begin
         Put_U32 (D, Section (D, Section_Cells), 16#FFFF_FFFF#);
         Save (D);
      end;
      Expect_Image_Error ("malformed: cell count beyond Natural");

      if Ada.Directories.Exists (Path) then
         Ada.Directories.Delete_File (Path);
      end if;
   end Test_Malformed_Images;

   -------------------------------
   -- Test_Primitive_Exceptions --
   -------------------------------

   procedure Test_Install_After_Evaluation is

      --  Each round installs a term of about Width cells and evaluates it
      --  to a small value, leaving the term itself as garbage.  On a core
      --  of 4096 cells, three rounds without a collection between them do
      --  not fit; with one before each Install, any number do.

      Width  : constant := 1200;
      Rounds : constant := 10;

      H : constant Skit.Handles.Handle :=
            Skit.Handles.New_Handle (Core_Size => 4096);

      function Resolve (Name : String) return Object;

      -------------
      -- Resolve --
      -------------

      function Resolve (Name : String) return Object is
         pragma Unreferenced (Name);
      begin
         return Undefined;
      end Resolve;

      --  K 7 (I (I (... (I 0)))): the I chain is never needed.
      function Wide return Skit.Terms.Term is
         use Skit.Terms;
         Chain : Term := Const (0);
      begin
         for I in 1 .. Width loop
            Chain := Apply (Combinator (Skit.I), Chain);
         end loop;
         return Apply (Apply (Combinator (Skit.K), Const (7)), Chain);
      end Wide;

      Completed : Natural := 0;
      Correct   : Boolean := True;

   begin
      for Round in 1 .. Rounds loop
         H.Install (Wide, Resolve'Access);
         H.Evaluate;
         Correct := Correct and then H.Pop = Skit.To_Object (7);
         Completed := Completed + 1;
      end loop;

      Total := @ + 1;
      Put ("install after evaluation, repeatedly", 38);
      Ada.Text_IO.Set_Col (40);
      if Completed = Rounds and then Correct then
         Pass := @ + 1;
         Ada.Text_IO.Put_Line ("PASS");
      else
         Fail := @ + 1;
         Ada.Text_IO.Put_Line ("FAIL");
      end if;
   exception
      when E : others =>
         Total := @ + 1;
         Fail := @ + 1;
         Put ("install after evaluation, repeatedly", 38);
         Ada.Text_IO.Set_Col (40);
         Ada.Text_IO.Put_Line
           ("FAIL after" & Completed'Image & " rounds: "
            & Ada.Exceptions.Exception_Message (E));
   end Test_Install_After_Evaluation;

   procedure Test_Primitive_Exceptions is

      procedure Check (Name : String; Cond : Boolean);

      function Raises (Source : String) return Boolean;
      --  Evaluate Source on Handle; True if it raised.

      function Value (Source : String) return Object;
      --  Evaluate Source on Handle and pop the result.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

      ------------
      -- Raises --
      ------------

      function Raises (Source : String) return Boolean is
      begin
         Handle.Install
           (Skit.Compiler.Compile (Skit.Parser.Parse (Source, Bind'Access)),
            Resolve'Access);
         Handle.Evaluate;
         declare
            Discard : constant Object := Handle.Pop;
         begin
            return False;
         end;
      exception
         when others =>
            return True;
      end Raises;

      -----------
      -- Value --
      -----------

      function Value (Source : String) return Object is
      begin
         Handle.Install
           (Skit.Compiler.Compile (Skit.Parser.Parse (Source, Bind'Access)),
            Resolve'Access);
         Handle.Evaluate;
         return Handle.Pop;
      end Value;

      procedure Raise_Then_Recover (Source : String);
      --  Evaluate Source, which must raise, with an object beneath it on
      --  the stack. Then check that the object is still there and nothing
      --  else is, and that evaluations starting with a combinator and with
      --  a primitive both give their usual results.

      procedure Expect (Source : String; Result : Integer);
      --  Evaluate Source; check its value and that the stack is then empty.

      ------------
      -- Expect --
      ------------

      procedure Expect (Source : String; Result : Integer) is
      begin
         Check ("  then " & Source,
                Value (Source) = To_Object (Result)
                and then Handle.Stack_Empty);
      exception
         when E : others =>
            Check ("  then " & Source & ": "
                   & Ada.Exceptions.Exception_Message (E), False);
      end Expect;

      ------------------------
      -- Raise_Then_Recover --
      ------------------------

      procedure Raise_Then_Recover (Source : String) is
         Below : constant Object := To_Object (7);
      begin
         Handle.Push (Below);
         Check ("raise: " & Source, Raises (Source));
         Check ("  stack as before",
                not Handle.Stack_Empty
                and then Handle.Pop = Below
                and then Handle.Stack_Empty);
         Expect ("S K K 99", 99);
         Expect ("+ 1 1", 2);
         --  Leave the handle empty for the next case, whatever happened.
         while not Handle.Stack_Empty loop
            declare
               Discard : constant Object := Handle.Pop;
            begin
               null;
            end;
         end loop;
      end Raise_Then_Recover;

   begin
      Raise_Then_Recover ("#div 1 0");
      Raise_Then_Recover ("#div 1 0 5");
      Raise_Then_Recover ("+ 1 (#div 1 0)");
      Raise_Then_Recover ("+ 1 #fail");
      Raise_Then_Recover ("(\x.+ x 1) (#div 1 0)");
      Raise_Then_Recover ("S K K (#div 1 0)");

      --  An exception from the machine itself: the right fold keeps a
      --  pending call per element live, and runs out of heap. Many
      --  collections move the caller's stack before it does.
      Raise_Then_Recover ("sum (fromTo 1 2000)");
   end Test_Primitive_Exceptions;

   -------------------------
   -- Test_Representation --
   -------------------------

   procedure Test_Representation is

      use Interfaces;

      function To_Bits is
        new Ada.Unchecked_Conversion (Long_Float, Unsigned_64);
      function From_Bits is
        new Ada.Unchecked_Conversion (Unsigned_64, Long_Float);

      type Unsigned_64_Array is array (Positive range <>) of Unsigned_64;

      NaNs : constant Unsigned_64_Array :=
               [16#FFF9_0000_0000_0001#,   --  in the integer box
                16#FFFA_0000_0000_0003#,   --  in the primitive box: I
                16#FFFB_0000_0000_0000#,   --  in the application box
                16#FFF8_0000_0000_0000#,   --  x86's 0.0 / 0.0
                16#7FF0_0000_0000_0001#];  --  a signalling NaN

      Infinity : constant Unsigned_64 := 16#7FF0_0000_0000_0000#;

      procedure Check (Name : String; Cond : Boolean);

      function Round_Trip (X : Long_Float) return Long_Float
      is (To_Float (To_Object (X)));

      function Next (X : Integer) return Integer
      is (X + 1);
      --  Not static, so that Next (Max_Integer) is not folded where it
      --  would overflow (it is only called in the 32-bit word).

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Cond : Boolean) is
      begin
         Total := @ + 1;
         Put (Name, 38);
         Ada.Text_IO.Set_Col (40);
         if Cond then
            Pass := @ + 1;
            Ada.Text_IO.Put_Line ("PASS");
         else
            Fail := @ + 1;
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end Check;

   begin
      Ada.Text_IO.Put_Line
        ("Object representation:" & Word_Size'Image & "-bit");

      Check ("repr: Max_Integer round-trips",
             To_Integer (To_Object (Max_Integer)) = Max_Integer);
      Check ("repr: Min_Integer round-trips",
             To_Integer (To_Object (Min_Integer)) = Min_Integer);
      Check ("repr: 0.5 round-trips", Round_Trip (0.5) = 0.5);
      Check ("repr: -0.0 keeps its sign",
             To_Bits (Round_Trip (-0.0)) = To_Bits (-0.0));

      case Word_Size is
         when 64 =>
            Check ("repr: 0.1 round-trips exactly", Round_Trip (0.1) = 0.1);
            Check ("repr: Long_Float'Last round-trips",
                   Round_Trip (Long_Float'Last) = Long_Float'Last);
            Check ("repr: Long_Float'Model_Small",
                   Round_Trip (Long_Float'Model_Small)
                   = Long_Float'Model_Small);

            --  NaNs whose bits fall in, or next to, the boxes. Each must
            --  come back a float, and a NaN, never a boxed value. With
            --  validity checks on (-gnatVa), passing a NaN or an infinity
            --  as a float parameter raises Constraint_Error, so they are
            --  off here.

            pragma Validity_Checks (Off);

            for J in NaNs'Range loop
               declare
                  O : constant Object := To_Object (From_Bits (NaNs (J)));
               begin
                  Check ("repr: NaN" & J'Image & " stays a float",
                         Is_Float (O)
                         and then not Is_Integer (O)
                         and then not Is_Application (O)
                         and then O /= Skit.I
                         and then To_Bits (To_Float (O))
                                  = 16#7FF8_0000_0000_0000#);
               end;
            end loop;

            Check ("repr: infinity round-trips",
                   To_Bits (To_Float (To_Object (From_Bits (Infinity))))
                   = Infinity);

            pragma Validity_Checks (On);

         when others =>
            Check ("repr: integers wrap at 30 bits",
                   To_Integer (To_Object (Next (Max_Integer))) = Min_Integer);
            Check ("repr: 0.1 loses precision", Round_Trip (0.1) /= 0.1);
      end case;
   end Test_Representation;

   ---------
   -- Var --
   ---------

   function Var (V : String) return Stack_Operation_Type is
   begin
      return Push (Skit.Terms.Symbol (V));
   end Var;

end Skit.Tests;
