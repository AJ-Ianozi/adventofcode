pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers; use Ada.Containers;
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Maps;
procedure Day_02 is

   --  Each letter that has to be traveled
   type Opcode is (r, o, y, g, b, v);

   --  The vector to use for our program
   package Programs is new Vectors (Positive, Opcode); use Programs;

   --  This isn't in the standard?
   function Get_Char (F : File_Type) return Character is
      Result : Character;
   begin
      Ada.Text_IO.Get (F, Result);
      return Result;
   end Get_Char;

   --  Calculates the distance between two opcodes.
   function Distance (First, Second : Opcode) return Positive is
      First_Pos  : constant Natural := Opcode'Pos (First);
      Second_Pos : constant Natural := Opcode'Pos (Second);
   begin
      if First_Pos >= Second_Pos then
         return (Opcode'Pos (Opcode'Last) + 1) - (First_Pos - Second_Pos);
      else
         return abs (First_Pos - Second_Pos);
      end if;
   end Distance;

   function Run_Program (P : Programs.Vector) return Natural is
      Cur : Opcode := r;
      Result : Natural := 0;
   begin
      for Next of P loop
         Result := @ + Distance (Cur, Next);
         Cur := Next;
      end loop;
      return Result;
   end Run_Program;

   Input   : constant String := "input.txt";
   F       : File_Type;

   --  This will count how many moves.
   Moves : Natural := 0;

   --  This will hold our "program"
   Program : Programs.Vector;

   --  This holds our new program for part 2
   New_Program : Programs.Vector;

   --  This is our temporary opcode for part 2
   Tmp_Opcode : Opcode := r;

begin
   --  Open the file, load the program.
   Open (F, In_File, Input);
   while not End_Of_File (F) loop
      Program.Append (Opcode'Value ("" & Get_Char (F)));
   end loop;
   Close (F);

   --  Part one: calculate distance of the program as-is
   Moves := Run_Program (Program);
   Put_Line ("Moves:" & Moves'Image);

   --  Part two: rebuild the program based on distances.
   while Program.Length > 0 loop
      declare
         --  The list to regenerate every time we have a new program.
         package Distlists is new Ordered_Maps (Positive, Opcode);
         Temp_List : Distlists.Map;
         C : Programs.Cursor;
      begin
         --  Iterate the rest of the program sorting for distance.
         for Next of Program loop
            --  Add the distance to the ordered map using the opcode as key
            Temp_List.Include (Distance (Tmp_Opcode, Next), Next);
            --  Stop if the list has 6 or more items.
            exit when Temp_List.Length > Opcode'Pos (Opcode'Last);
         end loop;
         --  Set the cursor to the largest item we found
         Tmp_Opcode := Temp_List.Last_Element;
         --  Set the opcode in the new program to that item.
         New_Program.Append (Tmp_Opcode);

         --  Delete that item from the current program.
         C := Program.Find (Tmp_Opcode);
         --  If we did not find this in the program something is very wrong
         exit when C = No_Element;
         --  Delete the opcode.
         Program.Delete (C);
      end;
   end loop;

   --  Calculate based on the new program
   Moves := Run_Program (New_Program);
   Put_Line ("Optimized Moves:" & Moves'Image);

end Day_02;
