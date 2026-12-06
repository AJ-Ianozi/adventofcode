pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers; use Ada.Containers;
with Ada.Containers.Vectors;

procedure Day_03 is
   Input   : constant String := "input.txt";
   F       : File_Type;

   --  For storing our bitmap of "trees"
   type Tile is (Tree, Ground);

   package Tile_Vector is new Ada.Containers.Vectors
      (Index_Type   => Positive,
       Element_Type => Tile);
   package Tile_Matrix is new Ada.Containers.Vectors
      (Index_Type   => Positive,
       Element_Type => Tile_Vector.Vector,
       "="          => Tile_Vector."=");

   Forest : Tile_Matrix.Vector;

   --  Store our results
   Squares : Natural := 0;
   Rotated_Squares : Natural := 0;

begin
   --  Open the file, load the map.
   Open (F, In_File, Input);
   while not End_Of_File (F) loop
      declare
         Next_Row : constant Tile_Vector.Vector :=
            [for Ch of Get_Line (F) =>
               (if Ch = '#' then Tree
               elsif Ch = '.' then Ground
               else raise Constraint_Error)];
      begin
         Forest.Append (Next_Row);
      end;
   end loop;
   Close (F);

   --  Crawl through the map and count the squares.
   for Y in Forest.First_Index .. Forest.Last_Index loop
      --  Loop through each column except the last one.
      for X in Forest (Y).First_Index .. Forest (Y).Last_Index -1
         when Forest (Y) (X) = Tree --  Only find items where Forest is true
      loop
         --  X is a tree.  Loop the rest of the row that contains trees.
         for Sub_X in X + 1 .. Forest (Y).Last_Index
            when Forest (Y)(Sub_X) = Tree
         loop
            --  See if this is a simple square.
            declare
               X_Dist : constant Natural := Sub_X - X;
               Y_Check : constant Natural := Y + X_Dist;
            begin
               --  We already know that the top corners are trees, just check
               --  the bottom corners.  This can be done in an if statement.
               if
                  Y_Check <= Forest.Last_Index and then
                  Forest (Y_Check) (X) = Tree and then
                  Forest (Y_Check) (Sub_X) = Tree
               then
                  Squares := @ + 1;
               end if;
            end;
         end loop;
         --  Now calculate if it's a rotated square.
         --  Search forward to the next right-most corner wherever it may be
         for Sub_Y in Y .. Forest (Y).Last_Index loop
            for Sub_X in X + 1 .. Forest (Y).Last_Index
               when Forest (Sub_Y)(Sub_X) = Tree
            loop
               --  Calculate each of the next four corners for this "rotation"
               declare
                  Y_Dist : constant Natural := Sub_Y - Y;
                  X_Dist : constant Natural := Sub_X - X;
                  --  Next corners should be x_dist "y" and "y_dist" x
                  Y_Check_BR : constant Natural := Sub_Y + X_Dist;
                  X_Check_BR : constant Integer := Sub_X - Y_Dist;
                  Y_Check_BL : constant Natural := Y + X_Dist;
                  X_Check_BL : constant Integer := X - Y_Dist;
               begin
                  --  Validate then check if it's in there.
                  if
                     Y_Check_BR in
                        Forest.First_Index .. Forest.Last_Index
                     and then Y_Check_BL in
                        Forest.First_Index .. Forest.Last_Index
                     and then X_Check_BR in
                        Forest (Y).First_Index .. Forest (Y).Last_Index
                     and then X_Check_BL in
                        Forest (Y).First_Index .. Forest (Y).Last_Index
                     and then Forest (Y_Check_BR) (X_Check_BR) = Tree
                     and then Forest (Y_Check_BL) (X_Check_BL) = Tree
                  then
                     Rotated_Squares := @ + 1;
                  end if;
               end;
            end loop;
         end loop;
      end loop;
   end loop;

   Put_Line ("Squares:" & Squares'Image);
   Put_Line ("Rotated Squares:" & Rotated_Squares'Image);
end Day_03;
