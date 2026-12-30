from pathlib import Path

# Game Genie patcher for Game Boy and Game Boy Color games: Made by Imad (IMaster) Barakat 🇵🇸
# Syntax inspired by Al Sweigart's (Automate The Boring Stuff with Python)
# How it works:
#   Step 1: Decode passcode into a ROM address, replacement value, and optional compare value
#   Step 2: Apply matching byte changes to the ROM banks
# How to use it:
#   1. Upload clean ROM of .gb / .gbc game to use
#   2. Specify ROM's title (case sensitive)
#   3. input game genie codes (not case sensitive, use spaces to seperate codes, dashes are optional)
#   4. Run script, be patient if it delays for a bit
#   5. Recieve and Download modded ROM, and enjoy! 🎮

# Game Boy Game Genie codes use hexadecimal digits in an alphabetic code.
alphabet = '0123456789ABCDEF'

rom_name = input("ROM name: >").removesuffix(".gb").removesuffix(".gbc")
mod_name = input("Modded ROM name (optional): >").removesuffix(".gb").removesuffix(".gbc").lower().strip()
if mod_name == "":
    mod_name = f"modded_{rom_name}"
passcodes = input("Passcodes: >").upper().replace("-", "").split()

class InvalidPasscodeError(Exception):
    pass
    
def convert(password):
    try:
        if len(password) not in (6, 9):
            raise InvalidPasscodeError("Game Boy codes must contain 6 or 9 hexadecimal digits")
        for c in password:
            if c not in alphabet:
                raise InvalidPasscodeError("Game Boy codes may contain only hexadecimal digits")

        # Convert each code digit to hex
        n = [int(c, 16) for c in password]
        replace = (n[0] << 4) | n[1]
        # The code starts the address's top nibble complemented
        address = (((~n[5]) & 0xF) << 12) | (n[2] << 8) | (n[3] << 4) | n[4]
        if address > 0x7FFF:
            raise InvalidPasscodeError("Address is outside Game Boy ROM space")

        compare = None
        if len(n) == 9:
            encoded = (n[6] << 4) | n[8]
            rotated = (encoded >> 2) | ((encoded << 6) & 0xFC)
            compare = rotated ^ 0xBA

        print(f"address:{address}, {hex(address)},\n replace value: {replace}, \n compare value: {compare}")
        return address, replace, compare
    except InvalidPasscodeError as err:
        print(f"Error: '{err}' occured")
        return None
        
def patch_rom(Original, Mod, Codes):
    # Step 3
    try:
        with open(Original, "rb") as rom_file:
            ROM = bytearray(rom_file.read())
    except FileNotFoundError:
        print(f"Error: Could not find '{Original}', make sure it's in the same folder!")
        return

    bank_size = 0x4000
    if len(ROM) < 2 * bank_size or len(ROM) % bank_size != 0:
        print(f"Error: '{Original}' is not a valid whole-bank Game Boy ROM.")
        return

    for password in Codes: #Applies every code to convert()
        #Find and replace bytes accordingly
        result = convert(password.strip().upper().replace("-", ""))
        if result is None:
            continue
        address, replace, compare = result

        # The lower address window always maps to ROM bank 0
        if address < bank_size:
            offsets = (address,)
        else:
            # The upper address window maps across switchable ROM banks
            bank_offset = address - bank_size
            offsets = range(bank_size + bank_offset, len(ROM), bank_size)

        applied = False
        for offset in offsets:
            if compare is None or ROM[offset] == compare:
                ROM[offset] = replace
                applied = True
                print(f"Applied {password} at file offset 0x{offset:05X}: -> 0x{replace:02X}")
        if not applied:
            print(f"Skipped {password}: compare byte did not match in any applicable bank.")

    with open(Mod, "wb") as mod_file:
        mod_file.write(ROM)
    print(f"Successfully saved mod at {Mod}!")
if __name__ == "__main__":
    gbc_rom = Path(f"{rom_name}.gbc")
    original_rom = gbc_rom if gbc_rom.is_file() else Path(f"{rom_name}.gb")
    patch_rom(str(original_rom), f"{mod_name}.gbc", passcodes)
    #There, I did it in exactly 100 lines. Your welcome 😎