pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers; use Ada.Containers;
with Ada.Containers.Vectors;
procedure Day_01 is
   --  Holds our data we'll me matching and sorting
   type Box_ID is
      record
         ID    : Natural;
         Count : Natural := 1;
      end record;
   --  Generic vector, we only care about matching on IDs
   overriding function "=" (Left, Right : Box_ID) return Boolean is
      (Left.ID = Right.ID);
   package Lists is new Vectors (Positive, Box_ID); use Lists;
   --  Sorter helper-function.  Sort on count.
   function LT (Left, Right : Box_ID) return Boolean is
      (Left.Count < Right.Count);
   package Sorter is new Lists.Generic_Sorting (LT);
   Input   : constant String := "input.txt";
   F       : File_Type;
   --  List to contain the data
   List    : Lists.Vector;
   --  We'll multiply these together later
   Most_Common, Least_Common : Natural;
begin
   --  Open the file, parse the lists.
   Open (F, In_File, "input.txt");
   while not End_Of_File (F) loop
      declare
         New_ID : Box_ID := (ID => Natural'Value (Get_Line (F)), Count => 1);
         C : constant Cursor := List.Find (New_ID);
      begin
         if C = No_Element then
            List.Append (New_ID);
         else
            New_ID.Count := @ + Element (C).Count;
            List.Replace_Element (C, New_ID);
         end if;
      end;
   end loop;
   Close (F);
   --  Sort the list.
   Sorter.Sort (List);
   --  Loop through the first three elements in the set, multiplying them
   Least_Common := [for I in 1 .. 3 => List (I).ID]'Reduce ("*", 1);
   --  Loop through the last three elements in the set, multiplying them.
   Most_Common := [for I in reverse List.Last_Index - 2 ..
                              List.Last_Index => List (I).ID]'Reduce ("*", 1);

   Put_Line ("Most common: " & Most_Common'Image);
   Put_Line ("Least common: " & Least_Common'Image);
end Day_01;
