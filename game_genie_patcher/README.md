>>> Script Creator: Imad (IMaster) Barakat
>>> Date of Creation: 12/28/2026
>>> Name of Project: Game Genie Patcher for Ti-Boy CE

   This Script serves as an alternate to using Game Genie Codes on the Ti-84 plus CE emulator, Ti-Boy CE,
by applying the cheat code to the ROM, before turning it into AppVars, so that the ROM converter 
accepts it, along with the Game Genie Cheat itself.

How it works:
	What it does is convert a compatable game genie code (either 6-character or 9-character) into a list 
of 5bit strings which matches the Game Genie passcode alphabet ('A P Z L G I T Y E O X U K S V N'), with 
0 being "00000" and F being "11111". Then it deciphers the binary code into 3 distinct bytes of memory 
(one indicating the address to alter, a second being the current value, and a third being the new value 
replacing it), allowing for helpful cheats and alterations to the game if the right codes are inputted. 
Once the code is converted, the script alters the provided ROM using the values provided by the converter.
	
How to use it:
	It's very simple to use, and I even added the instructions in the form of comments in the python script:
	Oh, and make sure you have a clean and known version of the Gameboy ROM you want to add cheats to!
	1. Upload the clean ROM so that it and the python script are in the same place
	2. run the script, and input the exact name of the ROM (case sensitive), and click "Enter"
	(optional): Write a name for the modified ROM so you easily find it (if you don't want to do this, 
simply click "Enter" to continue.
	3. Enter any Game Genie code for the game (seperate each passcode by spaces), more than one is alright!
	4. Once you click "Enter", it should output the info about the converting smoothly, and a modified ROM.
	
	Once that's complete, you should either recieve a ROM with the name you chose for it, or simply the 
original title of the ROM, but with "modified_" appended to its name. Once you have that, simply take the
ROM, run it through the Ti-Boy CE ROM converter, and send the AppVars over to your Ti-84!

	Once you've done that, you should be good to go!
	
- Credits to the book "Automating the Boring stuff with Python" for teaching me the syntax necessary for this!
- and Credits to Galoob for the original Game Genie for NES, and Gameboy!