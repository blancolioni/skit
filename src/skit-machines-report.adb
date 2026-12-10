with Ada.Text_IO;
with Skit.Memory.Report;

procedure Skit.Machines.Report
  (This : Instance'Class)
is
begin
   --  The times are known only if timing was on (Set_Timing).
   if This.Timing then
      Ada.Text_IO.Put_Line
        ("Evaluation:"
         & Natural'Image (Natural (This.Eval_Time * 1000.0))
         & "ms");
      Ada.Text_IO.Put_Line
        ("GC:"
         & This.GC_Count'Image
         & " @"
         & Natural'Image (Natural (This.GC_Time * 1000.0))
         & "ms");
   else
      Ada.Text_IO.Put_Line ("GC:" & This.GC_Count'Image);
   end if;
   Skit.Memory.Report (This.Core);
end Skit.Machines.Report;
