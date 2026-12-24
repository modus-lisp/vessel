MODUS FOR PALM
==============

Modus is a small Lisp system with its own desk: memo pad, sketches, a
calculator, a Lisp prompt, Bluetooth networking and a signer for Nostr.
It is started from Palm OS and runs from an SD card.

WHICH PALMS
-----------
Tested on:  Tungsten|E2
On any other model the launcher says so, shows that model's code, and stops;
Palm OS carries on and nothing is changed.  Each model needs work and a test
version of its own before it is added here.  If you have another Palm and want
to help, open an issue with the code it shows, at
  https://github.com/modus-lisp/vessel

BEFORE YOU START
----------------
* BACK UP YOUR PALM (HotSync it).  Modus uses all of the Palm's RAM while it
  runs, and what Palm OS kept there is gone afterwards.
* Charge it.
* You need an SD card of 2 GB or less, formatted FAT, with 40 MB free.  The
  card is not erased: you only copy files to it.

INSTALL
-------
1. Copy everything in the folder "card" to the top of the SD card:
     MODUS.BIN   Modus
     MODUS.DAT   your settings and data (empty now; keep it when you update)
     MODUS.NEW   room for updates (optional, 15 MB)
     PALM        with the launcher in it.  If the card has a PALM folder, put
                 PALM/Launcher/MODUS.PRC in with what is there.
2. Put the card in the Palm.
3. In Palm OS's Launcher, choose the card in the menu at the top right, and
   tap the Modus icon.
No HotSync is needed.

A loading bar fills, then the desk appears.  The first time, set the clock
and, if taps land in the wrong place, the pen (Digitizer).

BACK TO PALM OS
---------------
Use "Back to Palm OS" in Modus, or press the reset button on the back.
If the Palm ever gets stuck, hold UP on the 5-way pad and press reset: that
always starts Palm OS without Modus.

REMOVE IT
---------
Delete the MODUS files, and PALM/Launcher/MODUS.PRC, from the card.  If you
installed the launcher below, delete "Modus" in Palm OS too (Launcher, menu,
Delete).

START MODUS AFTER EVERY RESET (optional)
----------------------------------------
This needs HotSync: install MODUS.PRC from the folder "palm-autostart", and
delete PALM/Launcher/MODUS.PRC from the card.  "Back to Palm OS"
then stays in Palm OS once; after any other reset Modus starts by itself, and
UP + reset gets you to Palm OS.

IF IT DOES NOT START
--------------------
A screen of small bars instead of the loading bar means the card could not be
read.  Hold UP and press reset, take the card out, put it back, try again;
then try another card.
Hold DOWN while the bar fills to start the version before the last update.

THE SIGNER
----------
It makes its key on the Palm and keeps it on the card, in MODUS.DAT.  Anyone
with the card has the key.  This is experimental software: do not give it a
key you cannot afford to lose.

Licences are in the folder "licences".  There is no warranty.
