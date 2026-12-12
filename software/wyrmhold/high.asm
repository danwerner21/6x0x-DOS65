;______________________________________________________________________________
;  high.asm - data that lives in the $A000-$B7FF window (Next Plan step 4)
;
;  INCLUDED LAST by wyrmhold.asm, after padding up to $A000.  Only data
;  read while task 0 is active may go here: never anything read between
;  vid_enter and vid_exit (HUD, dialog, shop, help, title or PRINTMSG
;  text stay in the main program).  tools/validate.py enforces this:
;  every label here is an interior map (SETW16 srcp) or message-log text
;  (PRINTMSG_MSG only).
;______________________________________________________________________________

;==============================================================================
; from wyrmhold.asm
;==============================================================================
intro_msg:
        .BYTE   "Welcome to Wyrmhold. Seek the castle and speak with its ruler.",0
q_quit:
        .BYTE   "Quit to DOS? (Y/N)",0
q_stay:
        .BYTE   "Adventure continues.",0
bad_key:
        .BYTE   "Press ? for help.",0
m_snd_all:
        .BYTE   "Sound: music and effects. (M changes it.)",0
m_snd_fx:
        .BYTE   "Sound: effects only.",0
m_snd_off:
        .BYTE   "Sound: off.",0

;==============================================================================
; from save.asm
;==============================================================================
m_saved:
        .BYTE   "Thy journey is saved.",0
m_save_inside:
        .BYTE   "Thou mayst save only under the open sky.",0
m_save_fail:
        .BYTE   "The save failed. Is the disk full or protected?",0
m_resumed:
        .BYTE   "Thy journey resumes. Press ? for help.",0
m_gentle:
        .BYTE   "A gentle quest: foes strike softer, wounds mend faster, gold comes freer.",0

;==============================================================================
; from world.asm
;==============================================================================
eastmere_src:
        .BYTE   "################################",0
        .BYTE   "#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#",0
        .BYTE   "#~~~==~~~~~~~~~~==~~~~~~~~==~~~#",0
        .BYTE   "#~~~==~~~~~~~~~~==~~~~~~~~==~~~#",0
        .BYTE   "#^^::::::::::::::::::::::::::^^#",0
        .BYTE   "#^^...^........::......^^....^^#",0
        .BYTE   "#.######.####..::..#########...#",0
        .BYTE   "#.#....#.#..#..::..#...S...#.&.#",0
        .BYTE   "#.#....#.#..#..::..#.......#.&.#",0
        .BYTE   "#.##.###.##.#..::..####.####...#",0
        .BYTE   "#..............::..............#",0
        .BYTE   "#.&&...hhhhhhhh::hhhhhhhh..&&&.#",0
        .BYTE   "#.&&...hhhhhhh~~~~hhhhhhh..&&&.#",0
        .BYTE   "#......hhhhhhh~~~~hhhhhhh......#",0
        .BYTE   "#.#####.hhhhhhh::hhhhhhh.#####.#",0
        .BYTE   "#.#...#........::........#...#.#",0
        .BYTE   "#.#.......&&...::...&&.......#.#",0
        .BYTE   "#.#####........::........#####.#",0
        .BYTE   "###############+################",0
        .BYTE   "################################",0

;----------------------------------------------------------------
; Valehaven: a village on the Valebrook.  The brook crosses the town
; (two bridges) fed by the mill pond's race (a footbridge); the
; healer-trader (S) north of the brook, fields ('h'), an orchard
; ('^' trees), flower beds ('&') and timber houses.  '+' is the exit.
;----------------------------------------------------------------
valehaven_src:
        .BYTE   "################################",0
        .BYTE   "#^^^.hhhhhh.........~~~~~~...^^#",0
        .BYTE   "#^^..hhhhhh.........~~~~~~~...^#",0
        .BYTE   "#^...hhhhhh..######.~~~~~~~....#",0
        .BYTE   "#............#....#..~~~~~.....#",0
        .BYTE   "#..#####.....#.S..#...~~.......#",0
        .BYTE   "#..#...#.&&..###.##...~~...^^..#",0
        .BYTE   "#..#...#.&&....::.....==...^^..#",0
        .BYTE   "#..##.##.......::.....~~.......#",0
        .BYTE   "#~~~~=~~~~~~~~~==~~~~~~~~~~~~~~#",0
        .BYTE   "#~~~~=~~~~~~~~~==~~~~~~~~~~~~~~#",0
        .BYTE   "#..............::..............#",0
        .BYTE   "#.&&.#####.....::....#######...#",0
        .BYTE   "#....#...#.....::....#.....#.^.#",0
        .BYTE   "#.^..#...#..^..::..^.#.....#...#",0
        .BYTE   "#....##.##.....::....###.###.^.#",0
        .BYTE   "#..............::..............#",0
        .BYTE   "#.hhhh..&&.....::.....&&..hhhh.#",0
        .BYTE   "###############+################",0
        .BYTE   "################################",0

;----------------------------------------------------------------
; The dragon's lair (32 x 20). '<' is stairs up (exit).  Upper halls
; of broken columns ('^'), a side vault, the black water with plank
; crossings and a rock island, the bone crypt ('%' bones), and the
; dragon's hall with the hoard.  Guards in entity.asm, the dragon at
; DRAGON_X/Y.
;----------------------------------------------------------------
dung_src:
        .BYTE   "################################",0
        .BYTE   "#<.....#..........#..........%.#",0
        .BYTE   "#......#..^....^..#....^...^..%#",0
        .BYTE   "#..............................#",0
        .BYTE   "#......#..........#..%.........#",0
        .BYTE   "####.###..^....^..#########...##",0
        .BYTE   "#.................#########.$.##",0
        .BYTE   "#..~~~~~~~~~~~.~~~~~~~~~~~~~~~~#",0
        .BYTE   "#..~~~~~~~~~~....~~~~~~~~~~~~~~#",0
        .BYTE   "#..==========....~~~~~~~~......#",0
        .BYTE   "#..~~~~~~~~~~....========......#",0
        .BYTE   "#..~~~~~~~~~~....~~~~~~~~......#",0
        .BYTE   "#..###########.############..###",0
        .BYTE   "#..........%....###########..###",0
        .BYTE   "#.%...................%......^.#",0
        .BYTE   "#...^....^...####..^..........%#",0
        .BYTE   "#............####........%.....#",0
        .BYTE   "#...^....^...####..^...........#",0
        .BYTE   "#......%.....####....%........$#",0
        .BYTE   "################################",0

;----------------------------------------------------------------
; Wyrmhold Castle (32 x 20): the gatehouse, a courtyard garden ('&'
; lawn, 'h' flower beds), the great hall of columns ('^') with the
; carpet (':') to the throne ('~', CASTLE_RULER_X/Y; the king's sprite
; sits on it), the guard room and the chapel.  '+' is the exit.
;----------------------------------------------------------------
castle_src:
        .BYTE   "################################",0
        .BYTE   "#....######################....#",0
        .BYTE   "#....#......hh.~.hh.......#....#",0
        .BYTE   "#.^..#...^.....::.....^...#..^.#",0
        .BYTE   "#....#.........::.........#....#",0
        .BYTE   "#....#...^.....::.....^...#....#",0
        .BYTE   "#.^..#.........::.........#..^.#",0
        .BYTE   "#....#...^.....::.....^...#....#",0
        .BYTE   "#....#.........::.........#....#",0
        .BYTE   "#....#.........::.........#....#",0
        .BYTE   "###.###########::###########.###",0
        .BYTE   "#..............::..............#",0
        .BYTE   "#&&hhh&&&&&&&..::..&&&&&&&hhh&&#",0
        .BYTE   "#&&hhh&&&hhh&..::..&hhh&&&hhh&&#",0
        .BYTE   "#&&hhh&&&&&&&..::..&&&&&&&hhh&&#",0
        .BYTE   "#..............::..............#",0
        .BYTE   "#############^.::.^#############",0
        .BYTE   "#############..::..#############",0
        .BYTE   "###############+################",0
        .BYTE   "################################",0

;----------------------------------------------------------------
; The Sunken Shrine (32 x 20). '<' returns to the overworld.  The
; entry gallery, the drowned nave (a causeway between sunken columns),
; the crypt, and the sanctum's mosaic ring ('h') round the bright pool,
; where the Wyrm Warden waits (WARDEN_X/Y).
;----------------------------------------------------------------
shrine_src:
        .BYTE   "################################",0
        .BYTE   "#<.....#~~~~~~~~~~~~~~~~~~.....#",0
        .BYTE   "#..^.^.#~~^~~~^~~~^~~~^~~~..^..#",0
        .BYTE   "#......===================.....#",0
        .BYTE   "#..^.^.#~~^~~~^~~~^~~~^~~~.....#",0
        .BYTE   "#......#~~~~~~~~~~~~~~~~~~..^..#",0
        .BYTE   "###.####~~~~~~~~~~~~~~~~~~.....#",0
        .BYTE   "###.######################.....#",0
        .BYTE   "###.............###########...##",0
        .BYTE   "#...............###########...##",0
        .BYTE   "#...^...^...^...#.^..........^.#",0
        .BYTE   "#...............#..hhhhhhhhhh..#",0
        .BYTE   "#.....~~~~~.....#..hhhhhhhhhh..#",0
        .BYTE   "#.....~~~~~........hhh~~~~hhh..#",0
        .BYTE   "#...............#..hhh~~~~hhh..#",0
        .BYTE   "#...^...^...^...#..hhhhhhhhhh..#",0
        .BYTE   "#...............#..hhhhhhhhhh..#",0
        .BYTE   "#...............#.^............#",0
        .BYTE   "################################",0
        .BYTE   "################################",0

;==============================================================================
; from ui.asm
;==============================================================================
yorn_badkey:
        .BYTE   "Press Y or N.",0

;==============================================================================
; from combat.asm
;==============================================================================
m_blocked:
        .BYTE   "Blocked!",0
m_treasure_gold:
        .BYTE   "The chest holds a purse of gold.",0
m_treasure_food:
        .BYTE   "The chest holds preserved provisions.",0
m_treasure_heal:
        .BYTE   "A healing draught restores thy wounds.",0
m_treasure_xp:
        .BYTE   "Old charts reveal useful lore.",0
m_treasure_cure:
        .BYTE   "A saint's cordial restores thee fully.",0
m_treasure_potion:
        .BYTE   "The chest holds a healing potion.",0
m_treasure_weapon:
        .BYTE   "A hidden armory improves thy weapon.",0
m_treasure_armor:
        .BYTE   "A hidden armory improves thy armor.",0
m_eastmere:
        .BYTE   "Eastmere. Its outfitter offers the realm's best equipment.",0
m_valehaven:
        .BYTE   "Valehaven. Its market offers cheap healing and provisions.",0
m_dungeon:
        .BYTE   "Ancient halls descend through black water toward the dragon.",0
m_dragon_wakes:
        .BYTE   "A furious roar rolls from the southern chamber.",0
m_dungeon_empty:
        .BYTE   "The flooded halls are silent. Their ancient master is dead.",0
m_world:
        .BYTE   "You return to the land of Wyrmhold.",0
m_dragon_fallen:
        .BYTE   "The dragon falls! Return to King Aldren at Wyrmhold Castle.",0
m_breath_warn:
        .BYTE   "The Dragon draws breath! Leave the glowing fire lane!",0
m_breath_miss:
        .BYTE   "Dragon fire tears through the chamber, but you stand clear.",0
m_poisoned:
        .BYTE   "The Snake's venom courses through your veins!",0
m_poison_tick:
        .BYTE   "Poison burns for 1 damage.",0
m_marsh_poison:
        .BYTE   "Marsh venom seeps through the mire!",0
m_skeleton_wakes:
        .BYTE   "The Skeleton wakes and leaves its guard post!",0
m_troll_regens:
        .BYTE   "The Troll's wounds begin to knit.",0
m_guard:
        .BYTE   "You brace for the enemy's next attack.",0
m_no_potion:
        .BYTE   "You have no healing potions.",0
m_potion_unused:
        .BYTE   "No potion is needed right now.",0
m_potion_drink:
        .BYTE   "You drink a healing potion.",0
m_critical:
        .BYTE   "Critical strike!",0
m_high_ground:
        .BYTE   "High ground adds 2 damage.",0
m_discover_cache:
        .BYTE   "Hidden cache! You recover 40 gold and 75 provisions.",0
m_discover_cairn:
        .BYTE   "The hilltop cairn blesses you with 5 maximum health.",0
m_discover_waystone:
        .BYTE   "Waystone: castle north; dragon lair east in the peaks; shrine south.",0
m_shortcut_cross:
        .BYTE   "You force the reed ford, losing health and provisions.",0
m_shortcut_weak:
        .BYTE   "The reed ford is too dangerous while so wounded.",0
m_shortcut_blocked:
        .BYTE   "A monster blocks the far side of the reed ford.",0

;==============================================================================
; from town.asm
;==============================================================================
t_nothing:
        .BYTE   "No one nearby answers.",0
t_bye:
        .BYTE   "Come again, adventurer.",0

;==============================================================================
; from castle.asm
;==============================================================================
m_castle:
        .BYTE   "Wyrmhold Castle. Aldren holds court beyond the banners.",0
c_approach:
        .BYTE   "Walk the carpet to the throne to address King Aldren.",0

;==============================================================================
; from shrine.asm
;==============================================================================
m_shrine_dormant:
        .BYTE   "Ancient runes bar this sunken place. Seek counsel at Wyrmhold Castle.",0
m_dung_sealed:
        .BYTE   "A dragon-marked ward seals the lair. The Wyrm Key is required.",0
m_shrine_empty:
        .BYTE   "The Sunken Shrine lies quiet. Its ancient guardian is gone.",0
