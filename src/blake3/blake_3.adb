--  SPDX-License-Identifier: ISC
--  Reference: /License.txt

with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Unchecked_Conversion;

package body Blake_3 is

   package INT renames Interfaces;

   --------------------------------------------------------------------
   --  b3_update
   --------------------------------------------------------------------
   procedure b3_update (self : blake3_hasher_Access; plain : String)
   is
      type data_type is array (plain'Range) of aliased IC.unsigned_char;
      function string_to_data is new Ada.Unchecked_Conversion (Source => String,
                                                               Target => data_type);
   begin
      if plain'Length = 0 then
         C_b3hasher_update (self, null, 0);
      else
         declare
            data : data_type := string_to_data (plain);
         begin
            C_b3hasher_update (self, data (data'First)'Access, plain'Length);
         end;
      end if;
   end b3_update;


   --------------------------------------------------------------------
   --  b3_finalize
   --------------------------------------------------------------------
   function b3_finalize (self : blake3_hasher_Access) return blake3_hash
   is
      result : blake3_hash;
      buffer : array (blake3_hash'Range) of aliased IC.unsigned_char;
   begin
      C_b3hasher_finalize (self, buffer (buffer'First)'Access, BLAKE3_OUT_LEN);
      for x in blake3_hash'Range loop
         result (x) := Character'Val (buffer (x));
      end loop;
      return result;
   end b3_finalize;


   --------------------------------------------------------------------
   --  b3_hashsize
   --------------------------------------------------------------------
   function b3_hashsize return Natural
   is
   begin
      return blake3_hash'Length;
   end b3_hashsize;


   --------------------------------------------------------------------
   --  char2hex
   --------------------------------------------------------------------
   function char2hex (quattro : Character) return hexrep
   is
      type halfbyte is mod 2 ** 4;
      type fullbyte is mod 2 ** 8;
      function halfbyte_to_hex (value : halfbyte) return Character;

      std_byte  : INT.Unsigned_8;
      work_4bit : halfbyte;
      result    : hexrep;

      function halfbyte_to_hex (value : halfbyte) return Character
      is
         zero     : constant Natural := Character'Pos ('0');
         alpham10 : constant Natural := Character'Pos ('a') - 10;
      begin
         case value is
            when 0 .. 9 => return Character'Val (zero + Natural (value));
            when others => return Character'Val (alpham10 + Natural (value));
         end case;
      end halfbyte_to_hex;

   begin
      std_byte   := INT.Unsigned_8 (Character'Pos (quattro));
      work_4bit  := halfbyte (INT.Shift_Right (std_byte, 4));
      result (1) := halfbyte_to_hex (work_4bit);

      work_4bit  := halfbyte (fullbyte (Character'Pos (quattro)) and 2#1111#);
      result (2) := halfbyte_to_hex (work_4bit);

      return result;
   end char2hex;


   --------------------------------------------------------------------
   --  hex2char
   --------------------------------------------------------------------
   function hex2char (ocho : hexrep) return Character
   is
      type halfbyte is mod 2 ** 4;
      function valid_zerofox (value : Character) return Boolean;
      function zerofox_to_halfbyte (value : Character) return halfbyte;

      std_byte : INT.Unsigned_8;
      nibble_0 : halfbyte;
      nibble_1 : halfbyte;

      function valid_zerofox (value : Character) return Boolean is
      begin
         case value is
            when '0' .. '9' | 'A' .. 'F' | 'a' .. 'f' => return True;
            when others => return False;
         end case;
      end valid_zerofox;

      function zerofox_to_halfbyte (value : Character) return halfbyte
      is
         zero     : constant Natural := Character'Pos ('0');
         uppalpha : constant Natural := Character'Pos ('A') - 10;
         lowalpha : constant Natural := Character'Pos ('a') - 10;
      begin
         case value is
            when '0' .. '9' => return halfbyte (Character'Pos (value) - zero);
            when 'A' .. 'F' => return halfbyte (Character'Pos (value) - uppalpha);
            when 'a' .. 'f' => return halfbyte (Character'Pos (value) - lowalpha);
            when others => return 0;  --  impossible
         end case;
      end zerofox_to_halfbyte;

      use type INT.Unsigned_8;
   begin
      if not valid_zerofox (ocho (1)) or else not valid_zerofox (ocho (2)) then
         raise invalid_hex_hash;
      end if;

      nibble_0 := zerofox_to_halfbyte (ocho (2));
      nibble_1 := zerofox_to_halfbyte (ocho (1));
      std_byte := INT.Unsigned_8 (nibble_0) + (INT.Unsigned_8 (nibble_1) * 16);

      return Character'Val (std_byte);

   end hex2char;


   --------------------------------------------------------------------
   --  hex
   --------------------------------------------------------------------
   function hex (hash : blake3_hash) return blake3_hash_hex
   is
      result : blake3_hash_hex;
      index  : Positive := 1;
   begin
      for x in hash'Range loop
         result (index .. index + 1) := char2hex (hash (x));
         index := index + 2;
      end loop;
      return result;
   end hex;


   -------------------
   --  reverse_hex  --
   -------------------
   function reverse_hex (hash : blake3_hash_hex) return blake3_hash
   is
      --  allow invalid_hex_hash exception to pass

      result : blake3_hash;
      hex_index  : Positive := 1;
   begin
      for z in blake3_hash'Range loop
         result (z) := hex2char (hexrep (hash (hex_index .. hex_index + 1)));
         hex_index := hex_index + 2;
      end loop;
      return result;
   end reverse_hex;


   --------------------------------------------------------------------
   --  digest
   --------------------------------------------------------------------
   function digest (input_string : String) return blake3_hash
   is
      hasher : aliased Blake_3.blake3_hasher;
   begin
      Blake_3.b3_init (hasher'Unchecked_Access);
      Blake_3.b3_update (hasher'Unchecked_Access, input_string);
      return Blake_3.b3_finalize (hasher'Unchecked_Access);
   end digest;


   --------------------------------------------------------------------
   --  file_digest
   --------------------------------------------------------------------
   function file_digest (path : String; power : Positive := 16) return blake3_hash
   is
      use type Ada.Streams.Stream_Element_Offset;

      chunk_size : constant Ada.Streams.Stream_Element_Offset := 2 ** power;
      subtype Buffer_Type is Ada.Streams.Stream_Element_Array (1 .. chunk_size);
      type data_type is array (Buffer_Type'Range) of aliased IC.unsigned_char;

      hasher : aliased Blake_3.blake3_hasher;
      Buffer : Buffer_Type;
      File   : Ada.Streams.Stream_IO.File_Type;
      LastSE : Ada.Streams.Stream_Element_Offset;

      function buffer_to_data is new Ada.Unchecked_Conversion (Source => Buffer_Type,
                                                               Target => data_type);

   begin
      Blake_3.b3_init (hasher'Unchecked_Access);
      for attempt in 1 .. 3 loop
         begin
            Ada.Streams.Stream_IO.Open (File, Ada.Streams.Stream_IO.In_File, path);
            exit;
         exception
            when Ada.IO_Exceptions.Use_Error =>
               if attempt = 3 then
                  raise;
               end if;
               delay 0.1;
         end;
      end loop;
      loop
         Ada.Streams.Stream_IO.Read (File, Item => Buffer, Last => LastSE);
         declare
            data : data_type := buffer_to_data (Buffer);
         begin
            if LastSE = 0 then
               C_b3hasher_update (hasher'Unchecked_Access, null, 0);
            else
               C_b3hasher_update (self => hasher'Unchecked_Access,
                                  data => data (data'First)'Access,
                                  len  => IC.size_t (LastSE));
            end if;
         end;
         exit when LastSE < Buffer'Last;
      end loop;
      Ada.Streams.Stream_IO.Close (File);
      return Blake_3.b3_finalize (hasher'Unchecked_Access);
   exception
      when others =>
         if Ada.Streams.Stream_IO.Is_Open (File) then
            Ada.Streams.Stream_IO.Close (File);
         end if;
         return blake3_hash'(others => Character'First);
   end file_digest;

end Blake_3;
