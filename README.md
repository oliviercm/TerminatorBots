# Left 4 Bots 2
This is a complete rework of [Left 4 Bots (v1)](https://github.com/smilz0/Left4Bots/tree/V1). It has pretty much the same functionalities of the V1 but they have been improved, plus some new functionalities have been added.

***Please note: the goal of Left 4 Bots has always been to make the survivor bots more human-like, not to turn them into super zombie killing machines.***

The addon gives them some functions that the vanilla AI was missing, like defib dead players, scavenge gascans, deadstop special intefected etc, so their combat capabilities are also improved but they can also fail and fu** things up, sometimes. But isn't this part of the human behavior? :stuck_out_tongue:

Despite the use of the term **AI** there is no real AI/machine learning algorithm, it's just a bunch of `if then else`, so do not expect them to start learning and eventually become self-conscious and do things on their own acting perfectly in every situation.


### What changed?
Almost everything. The bots are more active while executing the orders, they can attack and shove infected and scavenge items. The **lead** order has been completely reworked and it will work on most maps, including finales. Now you can order each bot to follow another survivor or to go and hold a certain position. Bots have weapon preferences you can change. And more.

For more details, please check the videos i made about L4B2 on my [Youtube Channel](https://www.youtube.com/channel/UCS5k0e5UJr_GklgCd1j89Yg).


### Addon settings
The list of L4B2 settings can be found [HERE](https://github.com/smilz0/Left4Bots/blob/main/root/scripts/vscripts/left4bots_settings.nut).

You can change the settings by editing the file `ems/terminatorbots/cfg/settings.txt` or directly ingame with the following commands:
- Via chat: `!l4b settings [setting] [value]`
- Via console: `scripted_user_func l4b,settings,[setting],[value]`

Witch avoidance is off by default (`witch_avoidance_enabled = 0`). Enable it with `!l4b settings witch_avoidance_enabled 1` as an admin, or set `witch_avoidance_enabled = 1` in `terminatorbots/cfg/settings.txt`. Disabling it releases active avoidance holds, detours, and forced walking without cancelling scripted orders.

`witch_avoidance_radius` defaults to 140 units, plus bot hull clearance. Nearby Witches are detected by proximity even when a visibility trace misses them. The Witch does not need to be angry. For vanilla following, bots choose the reachable human ahead of their movement with the shortest estimated nav route. If no human is a plausible target, they fall back to movement direction. In solo play, the human beyond the Witch stays a possible target even if a bot is stopped or backing up. Bots use walkable nav-area openings to go through corners and doorways, even if that means temporarily moving farther from the player. Witch detours reject links that require jumps or climbs and check forced legs for floor support and player collision. The forced bypass ends outside the cylinder on the far side, with a checked nav route toward the target. If a later traversal isn't a walking leg, a sufficiently long, clear local continuation can end before it; normal movement takes over from there. For vanilla following, a bot already outside on the player's side can also hand control back when its current waypoint is reached or stops making progress, provided the current nav route to the player stays clear of the cylinder. Among the reachable exits it samples, the planner prefers the route that stays farthest from the Witch at its closest point. Shorter bypasses break ties, and extra distance from the Witch beyond the cylinder earns no bonus. The cylinder is still soft when calm: a narrow passage can use the inside lane if there is no wider route. A brief obstruction can pause a committed route without replacing its waypoints. Before sending the first detour waypoint or starting a hold, bots check for a clear nav route to a reachable human on their side of the Witch. A brief movement toward the Witch doesn't override that safe route. A closer human on the safe side can release a hold instead of keeping the bot aimed at its old target across the cylinder. Scripted orders can use the same tighter bypass when their destination is past the Witch. Only one bot at a time can use the inside lane of each unstartled Witch's cylinder. Other bots take a safe outside route if available or hold outside until the lane is clear. When the lane reopens, a waiting bot retries from where it is; it doesn't need to reach the yellow hold marker first. If no nearby grounded hold point is reachable, the planner releases its forced move and keeps checking the lane instead of repeatedly commanding an off-mesh position. Near sitting Witches, bots slow to a walk before entering the cylinder and while holding, even if they briefly hand movement back to vanilla because no grounded hold MOVE is safe. Standing and wandering Witches still trigger route avoidance but do not force a walking pace. They prefer a reachable hold with some room outside the ring. If a bot slips into a closed cylinder, it heads back out and waits there if its route to the player still crosses the cylinder. Outside the cylinder, they yield to vanilla movement while threatened by three nearby angry commons, a visible special infected, or a visible Tank. While the Witch is still unstartled, the cylinder closes to new entry at 25% rage (configurable with `witch_avoidance_rage_limit`). A bot already inside on a committed pass can finish after that cutoff, even if its scripted order changes or is cancelled. At 100% rage or as soon as the Witch starts chasing, the planner ignores her entirely and releases her avoidance holds and detours. Existing combat and order-pause behavior is separate from the cylinder planner. Bots never hold inside the cylinder: if they lose their crossing route, they try a reachable exit instead. During a reserved pass by a sitting Witch, the bot walks while inside unless the Witch's look-at target is that bot. This replaces `witch_avoidance_walk_rage_limit`; set `witch_avoidance_walk` to `0` to disable forced walking. Explicit `witch` orders still let the assigned bot approach its target. Set the radius to `0` to disable route avoidance. Proximity-based order pauses and their optional auto-crown still apply, but Left4Bots does not issue Witch retreat commands.

To see the avoidance decisions, run `!l4b settings witch_avoidance_debug_duration 0.6`. Red rings show the preferred avoidance radius. The full ring turns gold when a bot has reserved the inside lane or another bot is blocking entry and magenta when the Witch is too agitated to allow new entry. The smaller orange ring shows the bypass's body clearance. Cyan marks the current forced MOVE, blue shows the remaining forced waypoints, and green marks the rejoin point and the start of the checked nav route beyond it. These lines are the plan, not the engine's exact footsteps. Yellow marks a hold and labels whether the lane is closed, a committed leg or rejoin is blocked, or no bypass could be verified. If an open lane has no checked bypass after repeated attempts, one bot can briefly try native navigation at walking pace without a forced MOVE. The display says `FOLLOW: native route check`. The attempt ends if the path leads too close to the Witch, entry closes before it gets inside, or it times out. Purple marks the guessed human follow target. Set the duration to `0` to hide the overlay.

### Addon commands
The list of L4B2 commands can be found [HERE](https://github.com/smilz0/Left4Bots/blob/main/COMMANDS.md) and can be seen [HERE](https://www.youtube.com/playlist?list=PLFEEMMIutAbsDQHsp6sMLiAo2l5682lqi).


### Want to customize the addon even further
and you know a bit about VScript?

Create a file named `left4bots_afterload.nut` and one named `left4bots_afterinit.nut` into the `script/vscript` directory and put only the L4B2 code you want to change in there.

`left4bots_afterload.nut` is automatically called by **L4B2** right after its .nut files are loaded and before the L4B2 settings are loaded and the addon fully initialized.

Here you can put the L4B2 functions you want to modify so your modified version will overwrite the base one.

For example if you want to change the logic to decide whether the bot is about to use meds, you simply add this function to the file with your own changes:

```nut
::Left4Bots.BotWillUseMeds <- function (bot)
{
	local totalHealth = bot.GetHealth() + bot.GetHealthBuffer();
	if (totalHealth >= 55) // <- look, i changed 45 to 55 because for me it's better
		return false;
	
	(...)
}
```

`left4bots_afterload.nut` is also called before the VScript `__CollectEventCallbacks`, so you can even alter the events here, like:

```nut
::Left4Bots.Events.OnGameEvent_round_start <- function (params)
```

and you can alter the [Left 4 Lib](https://github.com/smilz0/Left4Lib) functions as well, if you need to.

`left4bots_afterinit.nut` is called after the addon loaded the settings and finished its initialization. Here, for example, you can force your values to the addon settings:

```nut
Left4Bots.Settings.handle_l4d1_survivors = 1;
// ... or do whatever you want to do after the addon initialization
```

You aren't forced to add both the .nut files, only the one you use.

Now, if you want, you can pack your .nut files and upload your addon to the workshop adding both **Left 4 Bots 2** and **Left 4 Lib** as required addons.

This is better than duplicating the L4B2 files into your addon because this way you aren't creating conflicting addons, the end user will be able to switch between normal L4B2 and your version simply by enabling/disabling your addon in the addon list and (potentially) you won't need to update your addon every time i update mine.
