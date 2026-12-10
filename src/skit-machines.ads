private with Ada.Containers.Indefinite_Vectors;
private with Ada.Containers.Indefinite_Ordered_Maps;
private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Vectors;
private with Skit.Memory;

with Ada.Streams;

private package Skit.Machines is

   --  Inline_Always subprograms keep a documented Pre that, with assertions
   --  enabled, the inlined body cannot enforce; silence GNAT's "not enforced"
   --  warning while keeping the contract for documentation/static analysis.
   pragma Warnings
     (Off, "aspect ""Pre"" not enforced on inlined subprogram*");

   type Instance (Core_Size : Cell_Address) is tagged limited private;

   procedure Initialize (This : in out Instance'Class);

   function Append
     (This        : in out Instance'Class;
      Left, Right : Object)
      return Object
     with Inline_Always, Pre => Left /= Nil and then Right /= Nil;

   procedure Apply
     (This : in out Instance'Class);

   function Pop
     (This : in out Instance'Class)
      return Object
     with Inline_Always, Pre => not Stack_Empty (This);
   --  Popping an empty stack would read whatever cell 0 holds; the body
   --  asserts this too, because an inlined body does not check its Pre.

   procedure Push
     (This  : in out Instance'Class;
      Value : Object)
     with Inline_Always, Pre => Value /= Nil;

   function Stack_Empty
     (This : Instance'Class)
      return Boolean
     with Inline_Always;

   function Left
     (This : Instance'Class;
      App  : Object)
      return Object
     with Pre => Is_Application (App);

   function Right
     (This : Instance'Class;
      App  : Object)
      return Object
     with Pre => Is_Application (App);

   procedure Set_Left
     (This : in out Instance'Class;
      App  : Object;
      To   : Object)
     with Pre => Is_Application (App);

   procedure Set_Right
     (This : in out Instance'Class;
      App  : Object;
      To   : Object)
     with Pre => Is_Application (App);

   type Lazy_Argument_Array is array (Positive range <>) of Boolean;

   function Primitive
     (This      : in out Instance'Class;
      Primitive : Primitive_Evaluator_Interface'Class)
      return Object;

   procedure Bind
     (This  : in out Instance'Class;
      Name  : Object;
      Value : Object);

   function Lookup
     (This : Instance'Class;
      Name : Object)
      return Object
     with Pre => Is_Symbol (Name);

   procedure Register_Object_Class
     (This        : in out Instance'Class;
      Name        : String;
      Deserialize : Deserializer);
   --  Register a deserializer factory for foreign objects of class Name.

   function Bind_Object
     (This : in out Instance'Class;
      Obj  : not null Foreign_Reference)
      return Object
     with Post => Is_Foreign_Object (Bind_Object'Result);
   --  Take ownership of Obj, store it in the foreign-object registry, and
   --  return the Primitive-tagged object that references it.  The bound object
   --  starts pinned (an unconditional GC root) so it survives until it is
   --  safely stored in a rooted cell; call Unpin once it is.

   function Is_Bound_Object
     (This : Instance'Class;
      O    : Object)
      return Boolean;
   --  O references a slot of this machine's foreign-object registry that
   --  currently holds an object.

   procedure Unpin
     (This : in out Instance'Class;
      O    : Object)
     with Pre => Is_Bound_Object (This, O);
   --  Clear the pin on a bound foreign object; thereafter it is kept only
   --  while reachable from a root.

   procedure Free_Foreign_Objects (This : in out Instance'Class);
   --  Free every remaining foreign object (dispatching Free + reclaim).  For
   --  machine shutdown.

   function Foreign_Object_Ref
     (This : Instance'Class;
      O    : Object)
      return Foreign_Reference
     with Pre => Is_Bound_Object (This, O);
   --  The bound reference behind a foreign object (to serialize it).

   function Deserialize_Foreign
     (This     : Instance'Class;
      Class    : String;
      Bytes    : Ada.Streams.Stream_Element_Array;
      Children : Object_Array)
      return Foreign_Reference;
   --  Reconstruct a foreign object via the factory registered under Class;
   --  null if no such class is registered.

   procedure Evaluate
     (This      : in out Instance'Class;
      User_Data : access User_Data_Interface'Class);

   procedure Collect (This : in out Instance'Class);
   --  Collect garbage now, keeping what the machine's own roots reach.

   function Evaluated_Since_Collect (This : Instance'Class) return Boolean;
   --  Whether an evaluation has finished since the last collection, and so
   --  may have left garbage behind.  Install cannot collect, so it needs
   --  that garbage gone first (see Skit.Handles.Install).

   procedure Set_Step_Limit
     (This  : in out Instance'Class;
      Steps : Step_Count);
   --  Let each evaluation take at most Steps steps, or any number if
   --  Steps is 0.  A step is one reduction: of a combinator, or a call of
   --  a primitive.  An evaluation that would take more raises
   --  Step_Limit_Exceeded.

   procedure Set_Minimum_Free
     (This    : in out Instance'Class;
      Percent : Natural)
     with Pre => Percent <= 100;
   --  Make a collection that leaves less than Percent of one space free
   --  raise Memory_Exhausted, rather than let the evaluation go on
   --  collecting more and more often as its live cells fill the core.
   --  0 fails only when nothing is free.

   function Steps_Taken (This : Instance'Class) return Step_Count;
   --  The steps taken by the current evaluation, or by the last one if
   --  none is under way, whether or not it completed.

   procedure Set_Timing
     (This    : in out Instance'Class;
      Enabled : Boolean);
   --  Whether evaluations and collections time themselves, for Report.
   --  Off by default: with it off, the machine never reads
   --  Ada.Calendar.Clock, so a host where a clock read is costly, or that
   --  has no clock, can run it without one.

   function Evaluation_Time (This : Instance'Class) return Duration;
   --  The time that evaluations have taken while timing was on.

   function Collection_Time (This : Instance'Class) return Duration;
   --  The time that collections have taken while timing was on.

   function Debug_Image
     (This : Instance'Class;
      X    : Object)
      return String;

private

   package Primitive_Function_Vectors is
     new Ada.Containers.Indefinite_Vectors
       (Natural, Primitive_Evaluator_Interface'Class);

   package Environment_Maps is
     new Ada.Containers.Ordered_Maps
       (Key_Type     => Natural,  --  Symbol_Index of the name
        Element_Type => Object,
        "<"          => "<");

   --  Foreign-object registry.  A bound object occupies a slot indexed by
   --  Foreign_Object_Index.
   --  Pinned slots are unconditional GC roots (survive regardless of
   --  reachability); Marked is the per-collection live flag used by the mark
   --  and sweep phases.  A null Ref is a free slot, reused via Free_Slots.

   type Foreign_Slot is
      record
         Ref    : Foreign_Reference := null;
         Pinned : Boolean           := False;
         Marked : Boolean           := False;
      end record;

   package Foreign_Object_Vectors is
     new Ada.Containers.Vectors (Natural, Foreign_Slot);

   package Free_Slot_Vectors is
     new Ada.Containers.Vectors (Natural, Natural);

   package Class_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps
       (Key_Type     => String,
        Element_Type => Deserializer);

   subtype Register is Positive range 1 .. 4;
   --  Shared, temporally, between Eval_Combinator argument slots (R (1 ..
   --  Arg_Count), Arg_Count <= 4) and Advance_Primitive's frame/partial
   --  (R (1), R (2)).  Safe because the two never run concurrently -- see the
   --  Advancing_Primitive assertion in Eval_Combinator.

   type Internal_Register is (Stack, Control, Secondary_Stack, Base);
   --  Base holds the caller's stack while Evaluate runs, so that an
   --  exception can put it back. Like the others it is a GC root, which
   --  keeps it right when a collection moves the cells it refers to.
   type Internal_Register_Array is array (Internal_Register) of Object;

   type Instance (Core_Size : Cell_Address) is tagged limited
      record
         Internal          : Internal_Register_Array := [others => Nil];
         R                 : Object_Array (Register) := [others => Nil];
         Advancing_Primitive : Boolean := False;
         --  True only while Advance_Primitive is on the call stack; asserted
         --  False by Eval_Combinator so the two cannot clobber the shared R.
         Prims             : Primitive_Function_Vectors.Vector;
         Environment       : Environment_Maps.Map;
         Foreign           : Foreign_Object_Vectors.Vector;
         Free_Slots        : Free_Slot_Vectors.Vector;
         Classes           : Class_Maps.Map;
         GC_Time           : Duration := 0.0;
         GC_Count          : Counter := 0;
         Eval_Time         : Duration := 0.0;
         Evaluated         : Boolean := False;
         --  Set when an evaluation finishes, cleared by every collection.
         Step_Limit        : Step_Count := Step_Count'Last;
         Steps             : Step_Count := 0;
         --  The most steps an evaluation may take, Step_Count'Last for no
         --  limit, and the steps taken by the current or last evaluation.
         Minimum_Free      : Natural := 0;
         --  The fewest cells that a collection must leave free.
         Timing            : Boolean := False;
         --  Whether evaluations and collections add to Eval_Time and
         --  GC_Time, which needs the clock.
         Core              : Skit.Memory.Instance (Core_Size);
      end record;

   function Evaluated_Since_Collect (This : Instance'Class) return Boolean
   is (This.Evaluated);

   function Steps_Taken (This : Instance'Class) return Step_Count
   is (This.Steps);

   function Evaluation_Time (This : Instance'Class) return Duration
   is (This.Eval_Time);

   function Collection_Time (This : Instance'Class) return Duration
   is (This.GC_Time);
   function Left
     (This : Instance'Class;
      App  : Object)
      return Object
   is (Skit.Memory.Left (This.Core, App));

   function Right
     (This : Instance'Class;
      App  : Object)
      return Object
   is (Skit.Memory.Right (This.Core, App));

   function Is_Bound_Object
     (This : Instance'Class;
      O    : Object)
      return Boolean
   is (Is_Foreign_Object (O)
       and then Foreign_Object_Index (O) <= This.Foreign.Last_Index
       and then This.Foreign (Foreign_Object_Index (O)).Ref /= null);

end Skit.Machines;
