with Skit.Machines.Report;

------------------
-- Skit.Handles --
------------------

package body Skit.Handles is

   function To_Symbol_Object
     (This : Handle'Class;
      Name : String)
      return Object;

   -----------
   -- Apply --
   -----------

   procedure Apply (This : Handle'Class) is
   begin
      This.H.Machine.Apply;
   end Apply;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (This  : Handle'Class;
      Name  : String;
      Value : Object)
   is
   begin
      This.H.Machine.Bind (This.To_Symbol_Object (Name), Value);
   end Bind;

   -----------------
   -- Bind_Object --
   -----------------

   function Bind_Object
     (This : Handle'Class;
      Obj  : not null Foreign_Reference)
      return Object
   is
   begin
      return This.H.Machine.Bind_Object (Obj);
   end Bind_Object;

   ---------------------------
   -- Register_Object_Class --
   ---------------------------

   procedure Register_Object_Class
     (This        : Handle'Class;
      Name        : String;
      Deserialize : Deserializer)
   is
   begin
      This.H.Machine.Register_Object_Class (Name, Deserialize);
   end Register_Object_Class;

   -----------
   -- Unpin --
   -----------

   procedure Unpin
     (This : Handle'Class;
      O    : Object)
   is
   begin
      This.H.Machine.Unpin (O);
   end Unpin;

   --------------------------
   -- Free_Foreign_Objects --
   --------------------------

   procedure Free_Foreign_Objects (This : Handle'Class) is
   begin
      This.H.Machine.Free_Foreign_Objects;
   end Free_Foreign_Objects;

   --------------
   -- Evaluate --
   --------------

   procedure Evaluate
     (This : Handle'Class)
   is
   begin
      This.H.Machine.Evaluate (This.H.User_Data);
   end Evaluate;

   ----------------------
   -- Set_Minimum_Free --
   ----------------------

   procedure Set_Minimum_Free
     (This    : Handle'Class;
      Percent : Natural)
   is
   begin
      This.H.Machine.Set_Minimum_Free (Percent);
   end Set_Minimum_Free;

   --------------------
   -- Set_Step_Limit --
   --------------------

   procedure Set_Step_Limit
     (This  : Handle'Class;
      Steps : Step_Count)
   is
   begin
      This.H.Machine.Set_Step_Limit (Steps);
   end Set_Step_Limit;

   ----------------
   -- Set_Timing --
   ----------------

   procedure Set_Timing
     (This    : Handle'Class;
      Enabled : Boolean)
   is
   begin
      This.H.Machine.Set_Timing (Enabled);
   end Set_Timing;

   ---------------------
   -- Evaluation_Time --
   ---------------------

   function Evaluation_Time (This : Handle'Class) return Duration is
   begin
      return This.H.Machine.Evaluation_Time;
   end Evaluation_Time;

   ---------------------
   -- Collection_Time --
   ---------------------

   function Collection_Time (This : Handle'Class) return Duration is
   begin
      return This.H.Machine.Collection_Time;
   end Collection_Time;

   -----------------
   -- Steps_Taken --
   -----------------

   function Steps_Taken
     (This : Handle'Class)
      return Step_Count
   is
   begin
      return This.H.Machine.Steps_Taken;
   end Steps_Taken;

   -----------
   -- Image --
   -----------

   function Image
     (This : Handle'Class;
      Expr : Object)
      return String
   is
   begin
      return This.H.Machine.Debug_Image (Expr);
   end Image;

   -------------
   -- Install --
   -------------

   procedure Install
     (This     : Handle'Class;
      Top_Term : Skit.Terms.Term;
      Resolve  : not null access
        function (Name : String) return Object)
   is
   begin
      This.H.Machine.Push (This.Install (Top_Term, Resolve));
   end Install;

   -------------
   -- Install --
   -------------

   function Install
     (This     : Handle'Class;
      Top_Term : Skit.Terms.Term;
      Resolve  : not null access
        function (Name : String) return Object)
      return Object
   is

      use Skit.Terms;

      function Install (T : Term) return Object;

      -------------
      -- Install --
      -------------

      function Install (T : Term) return Object is
      begin
         if Is_Application (T) then
            return This.H.Machine.Append
              (Install (Get_Left (T)),
               Install (Get_Right (T)));
         elsif Is_Symbol (T) then
            return Resolve (Get_Symbol (T));
         elsif Is_Atom (T) then
            return Get_Atom (T);
         else
            raise Constraint_Error with
              "cannot install term: " & Image (T);
         end if;
      end Install;

   begin
      if This.H.Installing = 0
        and then This.H.Machine.Evaluated_Since_Collect
      then
         This.H.Machine.Collect;
      end if;

      This.H.Installing := @ + 1;
      begin
         return Result : constant Object := Install (Top_Term) do
            This.H.Installing := @ - 1;
         end return;
      exception
         when others =>
            This.H.Installing := @ - 1;
            raise;
      end;
   end Install;

   ----------
   -- Left --
   ----------

   function Left
     (This : Handle'Class;
      App  : Object)
      return Object
   is
   begin
      return This.H.Machine.Left (App);
   end Left;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (This : Handle'Class;
      Name : String)
      return Object
   is
   begin
      return This.H.Machine.Lookup
        (This.To_Symbol_Object (Name));
   end Lookup;

   ----------------
   -- New_Handle --
   ----------------

   function New_Handle
     (Core_Size : Natural := 256 * 1024;
      Writer    : Write_Handler := null;
      User_Data : access User_Data_Interface'Class := null)
      return Handle
   is
      H : constant Handle_Access :=
            new Handle_Record (Cell_Address (Core_Size - 1));
   begin
      H.Writer := Writer;
      H.Machine.Initialize;
      H.User_Data := User_Data_Reference (User_Data);
      return (H => H);
   end New_Handle;

   ---------
   -- Pop --
   ---------

   function Pop
     (This : Handle'Class)
      return Object
   is
   begin
      return This.H.Machine.Pop;
   end Pop;

   -----------------
   -- Stack_Empty --
   -----------------

   function Stack_Empty
     (This : Handle'Class)
      return Boolean
   is
   begin
      return This.H.Machine.Stack_Empty;
   end Stack_Empty;

   ---------------
   -- Primitive --
   ---------------

   function Primitive
     (This      : Handle'Class;
      Primitive : Primitive_Evaluator_Interface'Class)
      return Object
   is
   begin
      return This.H.Machine.Primitive (Primitive);
   end Primitive;

   ----------
   -- Push --
   ----------

   procedure Push
     (This : Handle'Class;
      X    : Object)
   is
   begin
      This.H.Machine.Push (X);
   end Push;

   ------------
   -- Report --
   ------------

   procedure Report (This : Handle'Class) is
   begin
      Skit.Machines.Report (This.H.Machine);
   end Report;

   -----------
   -- Right --
   -----------

   function Right
     (This : Handle'Class;
      App  : Object)
      return Object
   is
   begin
      return This.H.Machine.Right (App);
   end Right;

   ----------------------
   -- To_Symbol_Object --
   ----------------------

   function To_Symbol_Object
     (This : Handle'Class;
      Name : String)
      return Object
   is
      use Symbol_Maps;
      Position : constant Cursor := This.H.Map.Find (Name);
   begin
      if Has_Element (Position) then
         return Element (Position);
      else
         This.H.Vector.Append (Name);
         return Sym : constant Object :=
           Symbol (Natural (This.H.Vector.Last_Index))
         do
            This.H.Map.Insert (Name, Sym);
         end return;
      end if;
   end To_Symbol_Object;

   -------------------
   -- Intern_Symbol --
   -------------------

   function Intern_Symbol
     (This : Handle'Class;
      Name : String)
      return Object
   is
   begin
      return This.To_Symbol_Object (Name);
   end Intern_Symbol;

   -----------
   -- Write --
   -----------

   procedure Write
     (This : Handle'Class;
      Expr : Object)
   is
      S : constant String := This.Image (Expr);
   begin
      if This.H.Writer /= null then
         for Ch of S loop
            This.H.Writer (Ch);
         end loop;
      end if;
   end Write;

end Skit.Handles;
