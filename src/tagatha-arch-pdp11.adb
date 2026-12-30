with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Strings.Fixed;
with Ada.Unchecked_Conversion;

with Tagatha.Conversions;
with Tagatha.Names;

package body Tagatha.Arch.Pdp11 is

   use Ada.Strings.Unbounded;

   function Octal_Image (X : Word_64) return String;

   function Local_Label (L : Positive) return String;

   function Words (Content : Operand_Content) return Positive
   is (case Content is
          when General_Content        => 1,
          when Floating_Point_Content => 2);
   --  How much room a value takes in the frame, or on the stack

   type No_Operand_Instance is new Pdp11_Operand_Instance with null record;

   overriding function Image (This : No_Operand_Instance) return String
   is ("");

   type Frame_Operand_Instance is new Pdp11_Operand_Instance with
      record
         Offset : Integer;
      end record;
   --  An argument or a local, Offset bytes from R5

   overriding function Image (This : Frame_Operand_Instance) return String;

   type Result_Operand_Instance is new Pdp11_Operand_Instance with
      record
         Index : Result_Index;
      end record;

   overriding function Image (This : Result_Operand_Instance) return String;

   type Return_Operand_Instance is new Pdp11_Operand_Instance with
      record
         Index : Return_Index;
      end record;

   overriding function Image (This : Return_Operand_Instance) return String;

   type Temporary_Operand_Instance is new Pdp11_Operand_Instance with
      record
         R           : Natural;
         Last_Read   : Boolean;
      end record;

   overriding function Image
     (This : Temporary_Operand_Instance)
      return String;

   type Constant_Operand_Instance is new Pdp11_Operand_Instance with
      record
         Value    : Word_64;
         --  16 bits, or the 32 bits of a float
      end record;

   overriding function Image (This : Constant_Operand_Instance) return String;

   type External_Operand_Instance is new Pdp11_Operand_Instance with
      record
         Name    : Tagatha.Names.Tagatha_Name;
         Address : Boolean;
      end record;

   overriding function Image (This : External_Operand_Instance) return String;

   overriding function No_Operand
     (This  : Instance)
      return Operand_Interface'Class
   is (No_Operand_Instance'(Content => General_Content));

   overriding function Result_Operand
     (This    : Instance;
      Content : Operand_Content;
      Index : Result_Index)
      return Operand_Interface'Class
   is (Result_Operand_Instance'(Content => Content,
                                Index   => Index));

   overriding function Return_Operand
     (This    : Instance;
      Content : Operand_Content;
      Index : Return_Index)
      return Operand_Interface'Class
   is (Return_Operand_Instance'(Content => Content,
                                Index   => Index));

   overriding function Name_Operand
     (This    : Instance;
      Name    : String;
      Address  : Boolean;
      Imported : Boolean)
      return Operand_Interface'Class
   is (External_Operand_Instance'(Content => General_Content,
                                  Name    => Tagatha.Names.To_Name (Name),
                                  Address => Address));

   function To_Macro11_Label (Name : String) return String;

   function Next_Short_Label (This : in out Instance'Class) return String;
   --  A new label of the form n$. We never use one twice, because macro-11
   --  does not allow that.

   procedure Move
     (This     : in out Instance'Class;
      Src, Dst : String;
      Content  : Operand_Content);

   function Low_Accumulator (Image : String) return Boolean
   is (Image in "AC0" | "AC1" | "AC2" | "AC3");
   --  Whether LDF can load it, and STF store it

   function Branch_If (Op : Compare_Operator) return String
   is (case Op is
          when Op_EQ => "BEQ",
          when Op_NE => "BNE",
          when Op_LT => "BLT",
          when Op_LE => "BLE",
          when Op_GT => "BGT",
          when Op_GE => "BGE");

   function Inverse (Op : Compare_Operator) return Compare_Operator
   is (case Op is
          when Op_EQ => Op_NE,
          when Op_NE => Op_EQ,
          when Op_LT => Op_GE,
          when Op_LE => Op_GT,
          when Op_GT => Op_LE,
          when Op_GE => Op_LT);

   procedure Lengthen_Branches (This : in out Instance'Class);
   --  A branch reaches about 127 words. Use a jump where that may not do.

   procedure Truncate_Lines
     (This   : in out Instance'Class;
      Length : Natural);

   ----------------------
   -- Argument_Operand --
   ----------------------

   overriding function Argument_Operand
     (This    : Instance;
      Content : Operand_Content;
      Index : Argument_Index)
      return Operand_Interface'Class
   is
      Offset : Natural := 4;
      --  Above the old R5 and the return address
   begin
      for I in 1 .. Index - 1 loop
         Offset := Offset + 2 * Words (This.Layout.Arguments (I));
      end loop;
      return Frame_Operand_Instance'(Content, Offset);
   end Argument_Operand;

   -------------------
   -- Begin_Routine --
   -------------------

   overriding procedure Begin_Routine
     (This      : in out Instance;
      Name      : String;
      Arguments : Argument_Count;
      Results   : Result_Count;
      Locals    : Local_Count;
      Linkage   : Boolean;
      Layout    : Frame_Layout)
   is
      Size : Natural := 0;
   begin
      This.Layout := Layout;
      This.First_Line := Natural (This.Lines.Length);
      This.Compare_End := 0;
      This.R1_Address := Null_Unbounded_String;

      for I in 1 .. Locals loop
         Size := Size + 2 * Words (Layout.Locals (I));
      end loop;

      This.Put_Line (To_Macro11_Label (Name) & ":");
      This.Put_Instruction ("MOV", "R5", "-(SP)");
      This.Put_Instruction ("MOV", "SP", "R5");
      if Size = 2 then
         This.Put_Instruction ("TST", "-(SP)");
      elsif Size > 0 then
         This.Put_Instruction
           ("SUB", "#" & Octal_Image (Word_64 (Size)), "SP");
      end if;
   end Begin_Routine;

   ------------
   -- Branch --
   ------------

   overriding procedure Branch
     (This        : in out Instance;
      Operand     : Operand_Interface'Class;
      Condition   : Branch_Condition;
      Destination : Positive;
      Forward     : Boolean)
   is
      To : constant String := Local_Label (Destination);
   begin
      if Condition = Always then
         This.Put_Instruction ("BR", To);
      elsif This.Compare_End > 0
        and then This.Compare_End = Natural (This.Lines.Length)
        and then Operand in Temporary_Operand_Instance'Class
        and then Temporary_Operand_Instance (Operand).Last_Read
      then
         --  The comparison just before this one wrote Operand, because
         --  nothing else does that, and nobody else wants it.
         This.Truncate_Lines (This.Compare_Length);
         This.Put_Instruction
           (Branch_If
              (if Condition = NZ
               then This.Compare_Op
               else Inverse (This.Compare_Op)),
            To);
      else
         This.Put_Instruction ("TST", Operand.Image);
         This.Put_Instruction
           ((if Condition = Z then "BEQ" else "BNE"), To);
      end if;
      This.Compare_End := 0;
   end Branch;

   ----------
   -- Call --
   ----------

   overriding procedure Call
     (This           : in out Instance;
      Name           : Operand_Interface'class;
      Actuals        : Operand_Lists.List;
      Result_Count   : Natural;
      Returns        : Return_Content_Array)
   is
      Size : Natural := 0;
   begin
      for Arg of Actuals loop
         declare
            Content : constant Operand_Content :=
                        Pdp11_Operand_Instance'Class (Arg).Content;
         begin
            This.Move (Arg.Image, "-(SP)", Content);
            Size := Size + 2 * Words (Content);
         end;
      end loop;

      if Name in External_Operand_Instance'Class then
         This.Put_Instruction
           ("JSR", "PC", Name.Image);
      else
         This.Put_Instruction
           ("MOV", Name.Image, "R1");
         This.Put_Instruction
           ("JSR", "PC", "(R1)");
      end if;

      if Size > 0 then
         This.Put_Instruction
           ("ADD", "#" & Octal_Image (Word_64 (Size)), "SP");
      end if;
      This.R1_Address := Null_Unbounded_String;
   end Call;

   ----------------------
   -- Constant_Operand --
   ----------------------

   overriding function Constant_Operand
     (This     : Instance;
      Content  : Operand_Content;
      Value    : Word_64)
      return Operand_Interface'Class
   is
      Final_Value : Word_64 := Value;
   begin
      case Content is
         when Floating_Point_Content =>
            declare
               function To_Word_32 is
                 new Ada.Unchecked_Conversion (Float, Word_32);
               F_64 : constant Floating_Point_Constant :=
                        Conversions.Word_64_To_Floating_Point (Value);
               F_32 : constant Float := Float (F_64);
               W_32 : constant Word_32 := To_Word_32 (F_32);
            begin
               Final_Value := Word_64 (W_32);
            end;
         when General_Content =>
            Final_Value := Value mod 2 ** 16;
      end case;

      return Constant_Operand_Instance'(Content, Final_Value);
   end Constant_Operand;

   -----------------
   -- End_Routine --
   -----------------

   overriding procedure End_Routine
     (This : in out Instance)
   is
   begin
      This.Lengthen_Branches;
      This.Compare_End := 0;
   end End_Routine;

   ------------------
   -- Exit_Routine --
   ------------------

   overriding procedure Exit_Routine
     (This        : in out Instance)
   is
   begin
      This.Put_Instruction ("MOV", "R5", "SP");
      This.Put_Instruction ("MOV", "(SP)+", "R5");
      This.Put_Instruction ("RTS", "PC");
   end Exit_Routine;

   ------------------
   -- Fail_Routine --
   ------------------

   overriding procedure Fail_Routine
     (This        : in out Instance)
   is
   begin
      This.Put_Instruction ("MOV", "(SP)+", "R1");
      This.Put_Instruction ("MOV", "R5", "SP");
      This.Put_Instruction ("MOV", "(SP)+", "R2");
      This.Put_Instruction ("MOV", "(SP)+", "R0");
      This.Put_Instruction ("JMP", "__tagatha_exception_handler");
   end Fail_Routine;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : Constant_Operand_Instance)
      return String
   is
   begin
      return "#" & Octal_Image (This.Value);
   end Image;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : External_Operand_Instance)
      return String
   is
   begin
      return (if This.Address then "#" else "")
        & To_Macro11_Label (Tagatha.Names.To_String (This.Name));
   end Image;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : Frame_Operand_Instance)
      return String
   is
   begin
      return (if This.Offset < 0 then "-" else "")
        & Octal_Image (Word_64 (abs This.Offset)) & "(R5)";
   end Image;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : Result_Operand_Instance)
      return String
   is
   begin
      if This.Index = 1 then
         return (case This.Content is
                    when General_Content        => "R0",
                    when Floating_Point_Content => "AC1");
      else
         return Octal_Image (Word_64 (This.Index) * 2) & "(R5)";
      end if;
   end Image;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : Return_Operand_Instance)
      return String
   is
   begin
      if This.Index = 1 then
         return (case This.Content is
                    when General_Content        => "R0",
                    when Floating_Point_Content => "AC1");
      else
         return Octal_Image (Word_64 (This.Index) * 2) & "(SP)";
      end if;
   end Image;

   -----------
   -- Image --
   -----------

   overriding function Image
     (This : Temporary_Operand_Instance)
      return String
   is
      Prefix : constant String :=
                 (case This.Content is
                     when General_Content => "R",
                     when Floating_Point_Content => "AC");
   begin
      return Prefix & Character'Val (Character'Pos ('0') + This.R);
   end Image;

   ----------
   -- Jump --
   ----------

   overriding procedure Jump
     (This           : in out Instance;
      Name           : Operand_Interface'Class)
   is
   begin
      This.Put_Instruction ("JMP", Name.Image);
   end Jump;

   -----------------------
   -- Lengthen_Branches --
   -----------------------

   procedure Lengthen_Branches (This : in out Instance'Class) is
      use Ada.Strings.Fixed;

      package String_Maps is
        new Ada.Containers.Indefinite_Ordered_Maps (String, Natural);

      function Extra_Words (Operand : String) return Natural
      is (if Operand = ""
            or else Operand in "R0" | "R1" | "R2" | "R3" | "R4" | "R5"
                             | "SP" | "PC" | "-(SP)"
            or else Operand (Operand'First) = '('
            or else (Operand'Length = 3
                     and then Head (Operand, 2) = "AC")
          then 0 else 1);

      function Is_Long_Branch (Line : String) return Boolean
      is (Line'Length >= 5
          and then Line (Line'First) = 'B'
          and then Index (Line, " L") > 0);
      --  Those to labels of the form n$ are always short

      function Size (Line : String) return Natural;
      --  The most words that Line can take, once we are done

      function Size (Line : String) return Natural is
         Space : constant Natural := Index (Line, " ");
         Comma : constant Natural := Index (Line, ", ");
      begin
         if Line = ""
           or else Line (Line'First) = ';'
           or else Line (Line'Last) = ':'
         then
            return 0;
         elsif Is_Long_Branch (Line) then
            return 3;
         elsif Line (Line'First) = 'B'
           and then Line (Line'Last) = '$'
         then
            return 1;
         elsif Space = 0 then
            return 1;
         elsif Comma = 0 then
            return 1 + Extra_Words (Line (Space + 1 .. Line'Last));
         else
            return 1 + Extra_Words (Line (Space + 1 .. Comma - 1))
              + Extra_Words (Line (Comma + 2 .. Line'Last))
              + (if Line (Space - 1) = 'F' and then Line (Space + 1) = '#'
                 then 1 else 0);
         end if;
      end Size;

      Labels   : String_Maps.Map;
      Old      : Line_Lists.List;
      Position : Natural := 0;
      Skip     : Natural := This.First_Line;
      Kept     : Line_Lists.List;
   begin
      for Line of This.Lines loop
         if Skip > 0 then
            Skip := Skip - 1;
            Kept.Append (Line);
         else
            Old.Append (Line);
            declare
               Item : constant String := Trim (Line, Ada.Strings.Both);
            begin
               if Item /= "" and then Item (Item'Last) = ':' then
                  Labels.Include (Item (Item'First .. Item'Last - 1),
                                  Position);
               end if;
               Position := Position + Size (Item);
            end;
         end if;
      end loop;

      This.Lines := Kept;
      Position := 0;

      for Line of Old loop
         declare
            Item  : constant String := Trim (Line, Ada.Strings.Both);
            Space : constant Natural := Index (Item, " ");
         begin
            Position := Position + Size (Item);
            if Is_Long_Branch (Item)
              and then Labels.Contains (Item (Space + 1 .. Item'Last))
              and then abs (Labels (Item (Space + 1 .. Item'Last))
                            - Position) > 120
            then
               declare
                  Name : constant String :=
                           Item (Item'First .. Space - 1);
                  To   : constant String := Item (Space + 1 .. Item'Last);
               begin
                  if Name = "BR" then
                     This.Put_Instruction ("JMP", To);
                  else
                     for Op in Compare_Operator loop
                        if Branch_If (Op) = Name then
                           declare
                              Over : constant String :=
                                       This.Next_Short_Label;
                           begin
                              This.Put_Instruction
                                (Branch_If (Inverse (Op)), Over);
                              This.Put_Instruction ("JMP", To);
                              This.Name_Label (Over);
                           end;
                        end if;
                     end loop;
                  end if;
               end;
            else
               This.Put_Line (Line);
            end if;
         end;
      end loop;
   end Lengthen_Branches;

   -----------------
   -- Local_Label --
   -----------------

   overriding procedure Local_Label
     (This  : in out Instance;
      Label : Positive)
   is
   begin
      Parent (This).Local_Label (Label);
      This.R1_Address := Null_Unbounded_String;
   end Local_Label;

   -----------------
   -- Local_Label --
   -----------------

   function Local_Label (L : Positive) return String is
      Img : constant String := L'Image;
   begin
      return "L" & Img (2 .. Img'Last);
   end Local_Label;

   -------------------
   -- Local_Operand --
   -------------------

   overriding function Local_Operand
     (This    : Instance;
      Content : Operand_Content;
      Index : Local_Index)
      return Operand_Interface'Class
   is
      Offset : Integer := 0;
   begin
      for I in 1 .. Index loop
         Offset := Offset - 2 * Words (This.Layout.Locals (I));
      end loop;
      return Frame_Operand_Instance'(Content, Offset);
   end Local_Operand;

   ----------
   -- Move --
   ----------

   procedure Move
     (This     : in out Instance'Class;
      Src, Dst : String;
      Content  : Operand_Content)
   is
   begin
      if Src = Dst then
         null;
      elsif Content = Floating_Point_Content then
         if Low_Accumulator (Dst) then
            This.Put_Instruction ("LDF", Src, Dst);
         elsif Low_Accumulator (Src) then
            This.Put_Instruction ("STF", Src, Dst);
         else
            This.Put_Instruction ("LDF", Src, "AC0");
            This.Put_Instruction ("STF", "AC0", Dst);
         end if;
      elsif Src = "#0" then
         This.Put_Instruction ("CLR", Dst);
      else
         This.Put_Instruction ("MOV", Src, Dst);
      end if;
   end Move;

   ----------------
   -- Name_Label --
   ----------------

   overriding procedure Name_Label
     (This : in out Instance;
      Name : String)
   is
   begin
      This.Put_Line (Name & ":");
      This.R1_Address := Null_Unbounded_String;
   end Name_Label;

   ----------------------
   -- Next_Short_Label --
   ----------------------

   function Next_Short_Label (This : in out Instance'Class) return String is
   begin
      This.Last_Short := This.Last_Short + 1;
      declare
         Image : constant String := This.Last_Short'Image;
      begin
         return Image (2 .. Image'Last) & "$";
      end;
   end Next_Short_Label;

   -----------------
   -- Octal_Image --
   -----------------

   function Octal_Image (X : Word_64) return String is
      It  : Word_64 := X;
      Img : String (1 .. 12) := "000000000000";
      Last : Natural := Img'Last;
   begin
      if It = 0 then
         return "0";
      end if;

      for Ch of reverse Img loop
         Ch := Character'Val (It mod 8 + 48);
         It := It / 8;
         if It = 0 then
            return Img (Last .. Img'Last);
         end if;
         Last := Last - 1;
      end loop;
      return Img;
   end Octal_Image;

   ---------------------
   -- Put_Data_Buffer --
   ---------------------

   overriding procedure Put_Data_Buffer (This : in out Instance) is
      S : Unbounded_String;
      First : Boolean := True;
   begin
      if This.Data_Bits <= 8 then
         S := To_Unbounded_String ("    .byte ");
      else
         S := To_Unbounded_String ("    .word ");
      end if;
      for Value of This.Data_Buffer loop
         if First then
            S := S & Value;
            First := False;
         else
            S := S & "," & Value;
         end if;
      end loop;
      This.Put_Line (To_String (S));
      This.Data_Buffer.Clear;
   end Put_Data_Buffer;

   ---------------------
   -- Raise_Exception --
   ---------------------

   overriding procedure Raise_Exception
     (This    : in out Instance;
      E       : Operand_Interface'Class)
   is
   begin
      This.Put_Instruction ("MOV", "PC", "R0");
      This.Put_Instruction ("MOV", E.Image, "R1");
      This.Put_Instruction ("MOV", "R5", "R2");
      This.Put_Instruction ("JMP", "__tagatha_exception_handler");
   end Raise_Exception;

   -----------
   -- Retry --
   -----------

   overriding procedure Retry
     (This        : in out Instance;
      Destination : String)
   is
   begin
      This.Put_Instruction ("JMP", Destination);
   end Retry;

   -----------------------
   -- Temporary_Operand --
   -----------------------

   overriding function Temporary_Operand
     (This        : in out Instance;
      Index       : Temporary_Index;
      Content     : Operand_Content;
      First_Write : Boolean;
      Last_Read   : Boolean)
      return Operand_Interface'Class
   is
      R : Natural := 0;

      procedure Try
        (Register : Natural;
         Holds    : in out Temporary_Count);

      ---------
      -- Try --
      ---------

      procedure Try
        (Register : Natural;
         Holds    : in out Temporary_Count)
      is
      begin
         if R = 0
           and then Holds = (if First_Write then 0 else Index)
         then
            R := Register;
            Holds := (if Last_Read then 0 else Index);
         end if;
      end Try;

   begin
      case Content is
         when General_Content =>
            for T in This.Temps'Range loop
               Try (Natural (T), This.Temps (T));
            end loop;
         when Floating_Point_Content =>
            for T in This.Acc_Temps'Range loop
               Try (Natural (T), This.Acc_Temps (T));
            end loop;
      end case;

      if R = 0 then
         raise Constraint_Error with
           "no spare registers for temporary" & Index'Image;
      end if;

      return Temporary_Operand_Instance'(Content, R, Last_Read);

   end Temporary_Operand;

   ----------------------
   -- To_Macro11_Label --
   ----------------------

   function To_Macro11_Label (Name : String) return String is
   begin
      for I in Name'Range loop
         if Name (I) = '.' then
            return Name (Name'First .. I - 1)
              & "__"
              & To_Macro11_Label (Name (I + 1 .. Name'Last));
         end if;
      end loop;
      return Name;
   end To_Macro11_Label;

   --------------
   -- Transfer --
   --------------

   overriding procedure Transfer
     (This         : in out Instance;
      Dst          : Operand_Interface'Class;
      Src_1, Src_2 : Operand_Interface'Class;
      Op           : Operator)
   is
      subtype Any_Operand is Pdp11_Operand_Instance'Class;

      function Content
        (Operand : Operand_Interface'Class)
         return Operand_Content
      is (Any_Operand (Operand).Content);

      Src_1_Image : constant String := Src_1.Image;
      Src_2_Image : constant String := Src_2.Image;
      Dst_Image   : constant String := Dst.Image;

      function Memory (Address : Operand_Interface'Class) return String;
      --  How to get at the word at Address, plus the offset in Src_2. That
      --  counts in words. We load Address into R1 if we have to: that is
      --  never a temporary, so it is always free.

      procedure Move_Value
        (Src : Operand_Interface'Class;
         To  : String);

      procedure Compare;
      procedure Divide;
      procedure Simple_Operation;
      procedure Test_Zero (Skip : String);
      --  Set Dst to zero if we branch with Skip after testing Src_2, and
      --  otherwise to one

      -------------
      -- Compare --
      -------------

      procedure Compare is
         True_Label : constant String := This.Next_Short_Label;
         End_Label  : constant String := This.Next_Short_Label;
      begin
         if Content (Src_1) = Floating_Point_Content then
            --  This one compares its source with the accumulator
            declare
               Right : constant String :=
                         (if Low_Accumulator (Src_2_Image)
                          then Src_2_Image else "AC0");
            begin
               This.Move (Src_2_Image, Right, Floating_Point_Content);
               This.Put_Instruction ("CMPF", Src_1_Image, Right);
            end;
         elsif Src_2_Image = "#0" then
            This.Put_Instruction ("TST", Src_1_Image);
         else
            This.Put_Instruction ("CMP", Src_1_Image, Src_2_Image);
         end if;

         This.Compare_Op := Op;
         This.Compare_Length := Natural (This.Lines.Length);
         This.Put_Instruction (Branch_If (Op), True_Label);
         This.Put_Instruction ("CLR", Dst_Image);
         This.Put_Instruction ("BR", End_Label);
         This.Put_Line (True_Label & ":");
         This.Put_Instruction ("MOV", "#1", Dst_Image);
         This.Put_Line (End_Label & ":");
         This.Compare_End := Natural (This.Lines.Length);
      end Compare;

      ------------
      -- Divide --
      ------------

      procedure Divide is
      begin
         --  This needs an even register and the next one, and R0 may already
         --  have the result of the routine
         This.Put_Instruction ("MOV", "R0", "-(SP)");
         This.Put_Instruction ("MOV", Src_1_Image, "R1");
         This.Put_Instruction ("SXT", "R0");
         This.Put_Instruction ("DIV", Src_2_Image, "R0");
         if Op = Op_Divide then
            This.Put_Instruction ("MOV", "R0", "R1");
         end if;
         This.Put_Instruction ("MOV", "(SP)+", "R0");
         This.Put_Instruction ("MOV", "R1", Dst_Image);
      end Divide;

      ------------
      -- Memory --
      ------------

      function Memory (Address : Operand_Interface'Class) return String is
         Offset : constant Word_64 :=
                    (Constant_Operand_Instance (Src_2).Value * 2)
                      mod 2 ** 16;

         function At_Register (R : String) return String
         is ((if Offset = 0 then "" else Octal_Image (Offset))
             & "(" & R & ")");

      begin
         if Address in Constant_Operand_Instance'Class then
            return "@#" & Octal_Image
              ((Constant_Operand_Instance (Address).Value + Offset)
               mod 2 ** 16);
         elsif Address in Temporary_Operand_Instance'Class then
            return At_Register (Address.Image);
         else
            if This.R1_Address /= Address.Image then
               This.Put_Instruction ("MOV", Address.Image, "R1");
               This.R1_Address := To_Unbounded_String (Address.Image);
            end if;
            return At_Register ("R1");
         end if;
      end Memory;

      ----------------
      -- Move_Value --
      ----------------

      procedure Move_Value
        (Src : Operand_Interface'Class;
         To  : String)
      is
      begin
         This.Move (Src.Image, To, Content (Src));
      end Move_Value;

      ----------------------
      -- Simple_Operation --
      ----------------------

      procedure Simple_Operation is
         Swap  : constant Boolean :=
                   Src_2_Image = Dst_Image and then Op /= Op_Subtract;
         --  Do not overwrite the right side before we use it. The others do
         --  not mind which side is which.
         Left  : constant String :=
                   (if Swap then Src_2_Image else Src_1_Image);
         Right : constant String :=
                   (if Swap then Src_1_Image else Src_2_Image);
         To    : constant String :=
                   (if Op = Op_Subtract and then Right = Dst_Image
                    then "R1" else Dst_Image);
      begin
         This.Move (Left, To, General_Content);
         case Op is
            when Op_Add =>
               if Right = "#1" then
                  This.Put_Instruction ("INC", To);
               else
                  This.Put_Instruction ("ADD", Right, To);
               end if;
            when Op_Subtract =>
               if Right = "#1" then
                  This.Put_Instruction ("DEC", To);
               else
                  This.Put_Instruction ("SUB", Right, To);
               end if;
            when Op_And =>
               --  BIC clears the bits that are set in its source
               if not Swap and then Src_2 in Constant_Operand_Instance'Class
               then
                  This.Put_Instruction
                    ("BIC",
                     "#" & Octal_Image
                       (2 ** 16 - 1
                        - Constant_Operand_Instance (Src_2).Value),
                     To);
               else
                  This.Put_Instruction ("MOV", Right, "R1");
                  This.Put_Instruction ("COM", "R1");
                  This.Put_Instruction ("BIC", "R1", To);
               end if;
            when Op_Or =>
               This.Put_Instruction ("BIS", Right, To);
            when Op_Xor =>
               This.Put_Instruction ("MOV", Right, "R1");
               This.Put_Instruction ("XOR", "R1", To);
            when others =>
               raise Program_Error;
         end case;
         This.Move (To, Dst_Image, General_Content);
      end Simple_Operation;

      ---------------
      -- Test_Zero --
      ---------------

      procedure Test_Zero (Skip : String) is
         Label : constant String := This.Next_Short_Label;
      begin
         This.Put_Instruction ("CLR", "R1");
         if Content (Src_2) = Floating_Point_Content then
            This.Put_Instruction ("LDF", Src_2_Image, "AC0");
            This.Put_Instruction ("TSTF", "AC0");
         else
            This.Put_Instruction ("TST", Src_2_Image);
         end if;
         This.Put_Instruction (Skip, Label);
         This.Put_Instruction ("INC", "R1");
         This.Name_Label (Label);
         This.Put_Instruction ("MOV", "R1", Dst_Image);
      end Test_Zero;

   begin
      case Op is
         when Op_Identity =>
            if Content (Src_2) /= Content (Dst) then
               raise Constraint_Error with
                 "cannot convert between integers and floats on the pdp-11";
            end if;
            Move_Value (Src_2, Dst_Image);

         when Op_Negate =>
            if Content (Src_2) = Floating_Point_Content then
               This.Put_Instruction ("LDF", Src_2_Image, "AC0");
               This.Put_Instruction ("NEGF", "AC0");
               This.Put_Instruction ("STF", "AC0", Dst_Image);
            else
               This.Move (Src_2_Image, Dst_Image, General_Content);
               This.Put_Instruction ("NEG", Dst_Image);
            end if;

         when Op_Not =>
            Test_Zero ("BNE");

         when Op_Test =>
            Test_Zero ("BEQ");

         when Op_Dereference =>
            This.Move (Memory (Src_1), Dst_Image, Content (Dst));

         when Op_Store =>
            Move_Value (Src_1, Memory (Dst));

         when Floating_Point_Operator =>
            declare
               To : constant String :=
                      (if Low_Accumulator (Dst_Image)
                         and then Dst_Image /= Src_2_Image
                       then Dst_Image else "AC0");
            begin
               This.Move (Src_1_Image, To, Floating_Point_Content);
               This.Put_Instruction
                 ((case Floating_Point_Operator (Op) is
                     when Op_Fadd => "ADDF",
                     when Op_Fsub => "SUBF",
                     when Op_Fmul => "MULF",
                     when Op_Fdiv => "DIVF"),
                  Src_2_Image, To);
               This.Move (To, Dst_Image, Floating_Point_Content);
            end;

         when Compare_Operator =>
            Compare;

         when Op_Multiply =>
            --  An odd register gets just the low word
            This.Put_Instruction ("MOV", Src_1_Image, "R1");
            This.Put_Instruction ("MUL", Src_2_Image, "R1");
            This.Put_Instruction ("MOV", "R1", Dst_Image);

         when Op_Divide | Op_Mod =>
            Divide;

         when Op_Add | Op_Subtract | Op_And | Op_Or | Op_Xor =>
            Simple_Operation;
      end case;

      if Op in Op_Not | Op_Test | Op_Store | Op_Subtract | Op_And | Op_Xor
             | Op_Multiply | Op_Divide | Op_Mod
        or else This.R1_Address = Dst_Image
      then
         --  R1 may have something else now, or the address may be old
         This.R1_Address := Null_Unbounded_String;
      end if;
   end Transfer;

   --------------------
   -- Truncate_Lines --
   --------------------

   procedure Truncate_Lines
     (This   : in out Instance'Class;
      Length : Natural)
   is
   begin
      while Natural (This.Lines.Length) > Length loop
         This.Lines.Delete_Last;
      end loop;
   end Truncate_Lines;

end Tagatha.Arch.Pdp11;
