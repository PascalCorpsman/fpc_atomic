# FPC Atomic

Author   : Uwe Schächterle (Corpsman)  
Homepage : https://www.Corpsman.de  
Source   : https://github.com/PascalCorpsman/fpc_atomic  
Wiki     : https://en.wikipedia.org/wiki/Atomic_Bomberman

## Description
FPC Atomic is an open-source reimplementation of the Atomic Bomberman (1997) game engine focused on network multiplayer. The goal is to make the game playable over TCP/IP instead of the original IPX protocol, not to replace the original game feature for feature. **The original single-player mode is outside the project's scope and will not be added.** AI opponents are available in hosted network matches, not as a separate single-player mode.

FPC Atomic does not ship the original game's graphics or audio. You can extract them from your own Atomic Bomberman CD using the launcher, or generate an alternative asset set without the CD. Both options are described below.


## Preview:

Original assets extracted from the game CD:
![](https://www.myabandonware.com/media/screenshots/a/atomic-bomberman-ik0/atomic-bomberman_10.png)

Since version 0.14002, FPC Atomic has supported multiple "free" asset sets, which are randomly generated during installation and can also be regenerated later. Below are examples of the four available asset groups:

Flat:<br>
![](documentation/preview_flat.png)

Pixel:<br>
![](documentation/preview_pixel.png)

Retro:<br>
![](documentation/preview_retro.png)

Soft:<br>
![](documentation/preview_soft.png)

## What needs to be done to play the game?
The steps shown here are only needed to be done once (for installation).

**No CD?** Skip steps 1 and 4: on the first start the launcher asks where the graphics and sounds should come from. Choose **Generate own**, pick one of four styles and play after about 15 seconds; the launcher computes everything (figure, bombs, maps, menus, schemes, game sounds, menu music), the other three styles follow in the background. **Setup...** in the launcher asks again any time. See the [graphics manual](GRAPHICS_MANUAL.md).

![](http://www.plantuml.com/plantuml/proxy?cache=no&src=https://raw.githubusercontent.com/PascalCorpsman/fpc_atomic/main/documentation/installation.plantuml)

1. get the Atomic Bomberman CD-content (buy the game it is worth it!) and store it on your harddrive  
   1.1 if you want all animations download and merge the expansion pack <del>from [here](https://www.oocities.org/timessquare/tower/4056/ani.html) or use this [direct download link](https://www.oocities.org/timessquare/tower/4056/download/ani.zip)</del> link is broken use [new link](https://www.geocities.ws/mheid.geo/download/ani.zip)  
   1.2 extract the content of ani.zip into the CD-Content "/DATA/ANI" subfolder
2. download the atomic_launcher from the latest release [here](https://github.com/PascalCorpsman/fpc_atomic/releases/latest) and store it on your harddisc<br>
![](documentation/asset_download_preview.png)<br>
   2.1 Linux users will need to 
   >
   > chmod +x atomic_launcher
   >
3. run the "atomic_launcher", click "check for updates" and then "Download and update files"<br>
   3.1 Linux users may need to run the following commands:
   >
   > sudo aptitude install libssl-dev
   >
4. on the first start the launcher asks where the graphics and sounds should come from: choose **Take them from the CD** (or click "CD extractor..." later), a wizard guides you through 4 steps, "Next" is only possible when the step is valid<br>
   4.1 CD content: select the folder that contains the "DATA" folder (it is searched automatically next to the game and on the CD drives), the wizard shows if the expansion pack (ani.zip) is missing<br>
   4.2 FPC Atomic folder: usually already set (the folder of the extractor)<br>
   4.3 choose "Only create missing files" or "Create all files again" and click "Start extraction"  
5. read the [manual](MANUAL.md)<br>
   5.5 if you are a Linux user run the "Linux_sound_install_script.sh"
6. start the game by executing "atomic_launcher" and enjoy
7. optional: create own graphics sets with **Graphics...** in the launcher and switch between them and the original with the arrows below the image, see the [graphics manual](GRAPHICS_MANUAL.md)

## Original sounds, voices, and music

The CD extractor imports original sound effects, voice clips, menu music, and in-game music for the maps. FPC Atomic uses these in the menus and in network matches, but it does not use every audio clip from the original game.

To hear the original audio, complete the CD extraction in step 4 and select **Sounds: Original (CD)** in the launcher. This works even with generated graphics. The default **Automatic** setting uses the selected graphics set's own audio when available. Generated sounds, voices, and menu music are not the original recordings.

Use **Test sounds** in the launcher to preview an explosion, a voice clip, and the start of the menu music. The preview works even when playback is switched off, so also check **Play sounds** and **Play music** in the launcher if audio is missing in the game. See [Sounds in the graphics manual](GRAPHICS_MANUAL.md#sounds) for details.

## How do i get updates ?
By using the launcher you can click the "check for update" feature to check wether there are updates available. If so, the launcher automatically asks you to download the updates.

## Differences to the original

- Implementation in TCP (instead of slow IPX)
- Custom AI implementation
- No dedicated single-player mode by design
- Joypad support via SDL2
- Missing online manual; use the [manual](MANUAL.md) provided in this repository instead (best UX if you have a .md viewer and can use the MANUAL.md that is shipped with the game after the CD-Content extraction).
- Pro gamers may discover additional differences due to guessing of the original functionality.
- The Carry Bomb feature is not yet implemented, atm the blue glove can only throw the bombs.

## Manual
See the [manual](MANUAL.md) for detailed information.

## FAQ
Q: The game tells me "Info : Not yet implemented."?<br>
A: Some entries in the original main menu are retained for appearance only. Use **Start Network** or **Join Network** to play; **Options** and **Exit Bomberman** also work. The **Single Player** entry is not a planned feature.

Q: I am running Linux and get the error "Could not detect X-Terminal program. Press OK to ignore and risk data corruption. Press Abort to kill the program." when trying to start a network game.<br>
A: This error occurs because the game cannot detect a "bash" shell on your Linux system. Try starting the server manually (see the [server control commands](MANUAL.md#server-control-commands) section in the manual), and then connect to the manually started server.

Q: I got "Error: could not find: DATA/ANI/xplode18.ani" warning during CD-Data Extraction<br>
A: This means, that you did not add the additional .ani file from step1, see [issue14](https://github.com/PascalCorpsman/fpc_atomic/issues/14) for more details or ignore and enjoy the game with a little less dead animations.

Q: I get a error message like this during startup: ![](documentation/OpenGL_Error.png)<br>
A: This usually means that you are running your machine with multiple graphiccards and selected the wrong one to play the game. Since FPC_Atomic ver. 0.13002 the game uses shader to render, this means that you need to switch your graphics card to "3D-mode".

Q: FPC_Atomic does not start on Kubuntu 24.04: "Unable to init the device, Error code :3"<br>
A: This means the bass driver ist not installed correctly, see [issue16](https://github.com/PascalCorpsman/fpc_atomic/issues/16) for resolution

## License
See the license.md file located at [license.md](license.md) for details about the license.

## What needs to be done to compile the code ?

1. Install Lazarus IDE from https://www.lazarus-ide.org/
2. Download dglopengl.pas from https://github.com/saschawillems/dglopengl and store it in the "units" folder
3. Download bass.pas from https://www.un4seen.com/ and store it in the "units" folder
   - Linux users: copy libbass.so to "/usr/lib/" or run "Linux_sound_install_script.sh"
   - Windows users: copy bass.dll from the bin folder into the repository root folder
4. Download synapse from http://www.ararat.cz/synapse/doku.php/download and store it in a new subfolder "synapse"
5. Install the following packages into the Lazarus IDE:
    - 'Lnet' from https://github.com/almindor/L-Net or the fixed version from https://github.com/PascalCorpsman/lnet
    - 'LazOpenGLContext' (from the list of available packages inside the IDE)
6. Download SDL2-Header from https://github.com/PascalCorpsman/SDL2-for-Pascal and store the content its "units" folder in a new subfolder "sdl2_for_pascal"
7. Add the paths from 4. and 6. as searchpaths for all .lpi files (at least client, launcher and server) (in the IDE project -> settings -> compilersettings -> paths). Ignore the not resolvable searchpaths.

Linux users: GTK3 is the widgetset to use, GTK2 is deprecated. How to build with GTK3 (Lazarus trunk, WSL) and the known differences are described in [BUILD_LINUX.md](BUILD_LINUX.md).

!! Attention !!

All *.lpi files are configured to create their compilation results into the root folder of the repository. If you do compile the code by your own, do not use the version from the bin folder anymore.

## What needs to be done to implement a own AI ?

The AI that is delivered with this repository is more a try than a real AI, and to be correct in words it's a agent not a real AI (it does not learn nor uses neural nets). If you want to write your own version you have two options:

- Implement a new AI with Free Pascal using this [template](https://github.com/PascalCorpsman/fpc_atomic/tree/main/ai_empty)
- Implement a new AI using the C [template](https://github.com/PascalCorpsman/fpc_atomic/tree/main/ai_c) (or use the C-interface to port it to your most favourite programing language)

Read the manual section [Console commands](MANUAL.md#console-commands) to load and unload your ai without the need to restart the application.

## External known sites which link to this repository
- https://osgameclones.com/atomic-bomberman/
- https://www.myabandonware.com/game/atomic-bomberman-bat

## Contributors
Idea : Interplay Productions  
Implementation : Uwe Schächterle  
Graphics & Leveldesign: Original assets copyrighted by Interplay Productions (must be provided by the user via CD extraction), or own graphics sets computed by the included graphics generator<br>
Testing : Uwe Schächterle
