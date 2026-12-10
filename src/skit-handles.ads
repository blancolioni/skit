private with Ada.Containers.Indefinite_Hashed_Maps;
private with Ada.Containers.Indefinite_Vectors;
private with Ada.Strings.Fixed.Hash;
private with Skit.Machines;
with Skit.Terms;

package Skit.Handles is

   type Write_Handler is access
     procedure (Ch : Character);

   type Handle is tagged private;

   function New_Handle
     (Core_Size : Natural := 256 * 1024;
      Writer    : Write_Handler := null;
      User_Data : access User_Data_Interface'Class := null)
      return Handle;

   procedure Evaluate
     (This : Handle'Class);
   --  Evaluate the expression on top of the stack. Raises
   --  Step_Limit_Exceeded or Memory_Exhausted when the evaluation passes
   --  a limit, and propagates what a primitive raises; after any of
   --  these, the stack is as it was below the expression, and the handle
   --  can evaluate again.

   --  Limits on each evaluation, for a host that runs code it doesn't
   --  trust to finish, such as a user's configuration. They belong to the
   --  handle, and are not saved in images. By default there are none.

   procedure Set_Step_Limit
     (This  : Handle'Class;
      Steps : Step_Count);
   --  Let each evaluation take at most Steps steps, or any number if
   --  Steps is 0. A step is one reduction: of a combinator, or a call of
   --  a primitive.

   procedure Set_Minimum_Free
     (This    : Handle'Class;
      Percent : Natural)
     with Pre => Percent <= 100;
   --  Raise Memory_Exhausted when a collection leaves less than Percent
   --  of the core's usable cells free, rather than go on collecting more
   --  and more often. With 0, only a core with nothing free fails.

   function Steps_Taken
     (This : Handle'Class)
      return Step_Count;
   --  The steps that the last evaluation took, whether or not it
   --  completed: a measure for choosing a step limit.

   function Pop
     (This : Handle'Class)
      return Object;
   --  Pop an object from the top of the stack and return it

   function Stack_Empty
     (This : Handle'Class)
      return Boolean;
   --  True when the evaluation stack holds no objects

   procedure Push
     (This : Handle'Class;
      X    : Object);

   procedure Apply (This : Handle'Class);

   function Left
     (This : Handle'Class;
      App  : Object)
      return Object
     with Pre => Is_Application (App);

   function Right
     (This : Handle'Class;
      App  : Object)
      return Object
     with Pre => Is_Application (App);

   function Install
     (This     : Handle'Class;
      Top_Term : Skit.Terms.Term;
      Resolve  : not null access
        function (Name : String) return Object)
      return Object;
   --  Build Top_Term into the machine using raw allocation; no GC can
   --  run, because intermediate objects are held on the Ada call stack
   --  and are invisible to the collector.  So Install collects first,
   --  when an evaluation has left garbage since the last collection:
   --  only the outermost Install, never one that Resolve makes while an
   --  enclosing build is still in Ada locals.  Running out of memory here
   --  means the machine is too small for the term.

   procedure Install
     (This     : Handle'Class;
      Top_Term : Skit.Terms.Term;
      Resolve  : not null access
        function (Name : String) return Object);
   --  Procedural version of Install, which pushes the result onto the stack

   procedure Write
     (This : Handle'Class;
      Expr : Object);
   --  Write an image of the expression on top of the stack
   --  using Writer.  If Writer was null, nothing is written.

   function Image
     (This : Handle'Class;
      Expr : Object)
      return String;

   function Primitive
     (This      : Handle'Class;
      Primitive : Primitive_Evaluator_Interface'Class)
      return Object;

   procedure Bind
     (This  : Handle'Class;
      Name  : String;
      Value : Object);

   function Lookup
     (This : Handle'Class;
      Name : String)
      return Object;

   function Intern_Symbol
     (This : Handle'Class;
      Name : String)
      return Object;
   --  The symbol object for Name, interning it if new.  Distinct from Lookup,
   --  which returns the value bound to Name; this returns the name's symbol.

   procedure Register_Object_Class
     (This        : Handle'Class;
      Name        : String;
      Deserialize : Deserializer);
   --  Register a deserializer factory for foreign objects of class Name,
   --  before loading any image that carries objects of that class.

   function Bind_Object
     (This : Handle'Class;
      Obj  : not null Foreign_Reference)
      return Object;
   --  Take ownership of Obj and return the object that references it.  The
   --  bound object starts pinned; call Unpin once it is stored in a rooted
   --  cell (see the fresh-bind hazard in ADR 0002).

   procedure Unpin
     (This : Handle'Class;
      O    : Object);
   --  Clear the pin on a bound foreign object.

   procedure Free_Foreign_Objects (This : Handle'Class);
   --  Free every remaining foreign object; call at machine shutdown.

   procedure Report (This : Handle'Class);
   --  Print the machine's collections and its memory, and the time that
   --  evaluations and collections took if timing was on.

   procedure Set_Timing
     (This    : Handle'Class;
      Enabled : Boolean);
   --  Whether evaluations and collections time themselves, for Report.
   --  Off by default: with it off, nothing reads Ada.Calendar.Clock, so a
   --  host where a clock read is costly, or that has no clock, can run a
   --  machine without one.

   function Evaluation_Time (This : Handle'Class) return Duration;
   --  The time that evaluations have taken while timing was on.

   function Collection_Time (This : Handle'Class) return Duration;
   --  The time that collections have taken while timing was on.

private

   package Symbol_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (String, Object, Ada.Strings.Fixed.Hash, "=");

   package Symbol_Vectors is
     new Ada.Containers.Indefinite_Vectors (Natural, String);

   type User_Data_Reference is access all User_Data_Interface'Class;

   type Handle_Record (Core_Size : Cell_Address) is limited
      record
         Machine   : Skit.Machines.Instance (Core_Size);
         Writer    : Write_Handler;
         Map       : Symbol_Maps.Map;
         Vector    : Symbol_Vectors.Vector;
         User_Data : User_Data_Reference;
         Installing : Natural := 0;
         --  How many Install calls are under way, nested through Resolve.
      end record;

   type Handle_Access is access Handle_Record;

   type Handle is tagged
      record
         H : Handle_Access;
      end record;

end Skit.Handles;
