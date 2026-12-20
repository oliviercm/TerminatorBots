// From repository root: sq tests/witch_avoidance.nut
// Standalone Squirrel tests. The nav mesh, visibility and bot commands are mocked.
class Vector {
	x = 0.0; y = 0.0; z = 0.0;
	constructor(a, b, c) { x = a.tofloat(); y = b.tofloat(); z = c.tofloat(); }
	function _add(v) { return Vector(x + v.x, y + v.y, z + v.z); }
	function _sub(v) { return Vector(x - v.x, y - v.y, z - v.z); }
	function _mul(s) { return Vector(x * s, y * s, z * s); }
	function Length() { return sqrt(x * x + y * y + z * z); }
}

::TEAM_SURVIVORS <- 2;
::BUTTON_DUCK <- 4;
::BUTTON_WALK <- 131072;
::Msg <- function (_) {};
::nearbyCommons <- 0;
::visibleSpecial <- false;
::visibleTank <- false;
::Left4Bots <- {
	Settings = { witch_avoidance_enabled = 1, witch_avoidance_radius = 140, witch_avoidance_rage_limit = 0.25, witch_avoidance_walk = 1, tracemask_others = 0, moveto_debug_duration = 0, witch_avoidance_debug_duration = 0.0 },
	Witches = {}, Survivors = {}, L4D1Survivors = {}, AIFuncs = {}, Logger = { Debug = Msg }, SurvivorsHeldOrIncapped = @() false,
	GetOtherAliveHumanSurvivors = @(userid) [],
	HasAngryCommonsWithin = @(origin, number, range, height) nearbyCommons >= number,
	HasVisibleSpecialInfectedWithin = @(bot, origin, range) visibleSpecial,
	GetNearestVisibleTankWithin = @(bot, origin, min, max) visibleTank
};
::IsPlayerABot <- @(ent) "isBot" in ent && ent.isBot;
::visibility <- true;
::witchRage <- 0.0;
::witchWanderRage <- 0.0;
::witchBurning <- 0;
::chasingWitch <- null;
::witchLookTarget <- null;
::commands <- [];
::walkButtons <- {};
::lines <- [];
::markers <- [];
::debugLabels <- [];
::DebugDrawText <- @(pos, text, viewCheck, duration) debugLabels.append(text);
::DebugDrawLine_vCol <- @(a, b, color, depth, duration) lines.append({ a = a, b = b, color = color, duration = duration });
::DebugDrawCircle <- @(pos, color, alpha, radius, depth, duration) markers.append({ pos = pos, color = color, radius = radius });
::Left4Utils <- {
	Min = @(a,b) a < b ? a : b, Max = @(a,b) a > b ? a : b,
	CanTraceTo = @(bot, witch, mask) visibility,
	BotCmdMove = @(bot, point) commands.append(point), BotCmdReset = @(bot) commands.append("reset"),
	IsButtonForced = @(bot, button) bot in walkButtons,
	PlayerForceButton = function (bot, button) { assert(button == BUTTON_WALK); walkButtons[bot] <- true; },
	PlayerUnForceButton = function (bot, button) { assert(button == BUTTON_WALK); if (bot in walkButtons) delete walkButtons[bot]; }
};
::NetProps <- {
	GetPropInt = @(ent, name) name == "movetype" ? 2 : (name == "m_bIsBurning" ? witchBurning : (name == "m_mobRush" && ent == chasingWitch ? 1 : 0)),
	GetPropEntity = @(ent, name) name == "m_clientLookatTarget" ? witchLookTarget : null,
	GetPropFloat = @(ent, name) name == "m_rage" ? witchRage : (name == "m_wanderrage" ? witchWanderRage : 0.0),
	SetPropInt = function (ent, name, value) {}
};

class Area {
	z = 0; id = 0;
	constructor(height, areaId) { z = height; id = areaId; }
	function GetCenter() { return Vector(0, 0, z); }
	function GetSizeX() { return 2000; }
	function GetSizeY() { return 2000; }
	function GetZ(pos) { return z; }
	function GetID() { return id; }
	function IsBlocked(team, ignoreNavBlockers) { return false; }
}
::floor <- Area(0, 1);
::upstairs <- Area(110, 2);
::hallway <- false;
::wallMin <- -38;
::wallMax <- 38;
class HallArea extends Area {
	function GetCenter() { return Vector(0, (wallMax + wallMin) / 2.0, z); }
	function GetSizeY() { return wallMax - wallMin; }
}
::hallArea <- HallArea(0, 3);
class RectArea extends Area {
	left = 0; right = 0; bottom = 0; top = 0;
	constructor(areaId, x1, x2, y1, y2) { id = areaId; left = x1; right = x2; bottom = y1; top = y2; }
	function GetCenter() { return Vector((left + right) * 0.5, (bottom + top) * 0.5, z); }
	function GetSizeX() { return right - left; }
	function GetSizeY() { return top - bottom; }
	function Distance(pos)
	{
		local dx = Left4Utils.Max(0, Left4Utils.Max(left - pos.x, pos.x - right));
		local dy = Left4Utils.Max(0, Left4Utils.Max(bottom - pos.y, pos.y - top));
		return sqrt(dx * dx + dy * dy);
	}
}
::cornerMap <- null;
::groundGap <- null;
::playerClipWall <- null;
::TraceLine <- function (trace)
{
	if (trace.start.x == trace.end.x && trace.start.y == trace.end.y && trace.start.z > trace.end.z)
	{
		local z = trace.start.z > 90 ? 110 : 0;
		if (cornerMap)
		{
			z = null;
			foreach (area in cornerMap)
				if (area.Distance(trace.start) < 0.01 && (z == null || area.z > z))
					z = area.z;
		}
		if (groundGap && trace.start.x > groundGap[0] && trace.start.x < groundGap[1])
			z = null;
		trace.hit <- z != null && trace.start.z >= z && trace.end.z <= z;
		trace.fraction <- trace.hit ? (trace.start.z - z) / (trace.start.z - trace.end.z) : 1.0;
		return;
	}
	trace.hit <- hallway && (trace.start.y < wallMin || trace.start.y > wallMax || trace.end.y < wallMin || trace.end.y > wallMax);
	if (playerClipWall != null && trace.mask == 33636363 &&
		(trace.start.x - playerClipWall) * (trace.end.x - playerClipWall) < 0)
	{
		trace.hit = true;
		return;
	}
	if (cornerMap)
	{
		local step = trace.end - trace.start;
		local samples = ceil(step.Length() / 5.0).tointeger() + 1;
		for (local i = 0; i <= samples; i++)
		{
			local point = trace.start + step * (i.tofloat() / samples);
			local inArea = false;
			foreach (area in cornerMap)
				if (area.Distance(point) < 0.01)
					inArea = true;
			if (!inArea)
			{
				trace.hit = true;
				return;
			}
		}
	}
};
Left4Utils.GetNavAreasFromBuildPath <- function (start, finish, goal, maxLength, team, ignoreBlockers, reversed)
{
	if (!cornerMap)
		return false;
	local step = finish.GetID() < start.GetID() ? 1 : -1;
	for (local i = finish.GetID(); i != start.GetID(); i += step)
		reversed.append(cornerMap[i - 10]);
	reversed.append(start);
	return true;
};
::NavMesh <- {
	function GetNearestNavArea(pos, dist, checkLOS, checkGround)
	{
		if (cornerMap)
		{
			local best = null, distance = dist + 0.01;
			foreach (area in cornerMap)
			{
				local d = area.Distance(pos);
				if (d < distance)
				{
					best = area;
					distance = d;
				}
			}
			return best;
		}
		if (hallway)
			return pos.y < wallMin - dist || pos.y > wallMax + dist ? null : hallArea;
		return pos.z > 72 ? upstairs : floor;
	}
};
class Witch {
	pos = null;
	activity = "ACT_TERROR_WITCH_IDLE";
	constructor(point) { pos = point; }
	function IsValid() { return true; }
	function GetOrigin() { return pos; }
	function GetSequence() { return 0; }
	function GetSequenceActivityName(seq) { return activity; }
}

dofile("root/scripts/vscripts/left4bots_witch.nut");
dofile("root/scripts/vscripts/left4bots_ai.nut");
local planner = Left4Bots.WitchAvoidance;
{
	local fixtureSettings = Left4Bots.Settings;
	dofile("root/scripts/vscripts/left4bots_settings.nut");
	assert(Left4Bots.Settings.witch_avoidance_enabled == 0 && !planner.IsEnabled(), "Witch avoidance is opt-in by default");
	Left4Bots.Settings = fixtureSettings;
}
local danger = { pos = Vector(0, 0, 0), radius = 160 };
local left = Vector(-320, 0, 0), right = Vector(320, 0, 0);
assert(planner.Crosses(left, right, danger), "outside endpoints can cross the cylinder");
assert(!planner.Crosses(Vector(-320, 0, 110), Vector(320, 0, 110), danger), "separate floors do not cross");
assert(planner.Crosses(Vector(-200, 0, 150), Vector(200, 0, -150), danger), "sloped segments are clipped to the height band");
assert(!planner.Crosses(Vector(20, 0, 0), right, danger, true), "outward escape is legal");
assert(planner.Crosses(Vector(20, 0, 0), left, danger, true), "escape must not move deeper first");
assert(planner.RouteConflict([Vector(20, 0, 0), right, left], [danger], true), "escaping doesn't permit re-entry");

// The native builder can report connected nav areas without a survivor-walkable portal.
local wallStart = Vector(-240, 0, 0), wallGoal = Vector(240, 0, 0);
cornerMap = [RectArea(10, -300, -60, -90, 90), RectArea(11, -60, 60, -90, 90), RectArea(12, 60, 300, -90, 90)];
cornerMap[1].z = 96;
assert(planner.BuildRoute(wallStart, wallGoal, cornerMap[0], cornerMap[2]) == null,
	"a level start and goal don't make an intermediate climb onto a tall wall walkable");
assert(planner.BuildFollowWalk(wallStart, wallGoal, cornerMap[0], cornerMap[2], [danger]) == null,
	"a partial corridor ending next to the Witch isn't a safe continuation");
assert(planner.Plan(wallStart, wallGoal, [danger]).kind == "hold", "don't force a Witch detour over the wall");
cornerMap[1].z = 12;
assert(planner.BuildRoute(wallStart, wallGoal, cornerMap[0], cornerMap[2]) != null, "permit ordinary walk-height steps");
cornerMap = [RectArea(10, -300, -60, -90, 90), RectArea(11, 60, 300, -90, 90)];
assert(planner.BuildRoute(wallStart, wallGoal, cornerMap[0], cornerMap[1]) == null, "don't bridge missing floor with an area-center shortcut");
cornerMap = null;
local span = [Vector(-90, 0, 0), Vector(90, 0, 0)];
assert(planner.WalkableLeg(null, span[0], span[1], floor, floor, []), "a supported flat leg remains walkable");
groundGap = [-35, 35];
assert(!planner.WalkableLeg(null, span[0], span[1], floor, floor, []), "body clearance alone can't validate a leg over unsupported ground");
groundGap = null;
playerClipWall = 0;
assert(!planner.WalkableLeg(null, span[0], span[1], floor, floor, []), "player clip blocks a forced walking leg");
playerClipWall = null;

local p = planner.Plan(left, right, [danger]);
assert(p.kind == "detour", "open floor has a detour");
local openPath = [left];
openPath.extend(p.route);
assert(!planner.RouteConflict(openPath, [danger]) && !planner.Contains(p.route.top(), danger), "open-floor path and exit clear the cylinder");
assert(planner.Plan(left, right, [danger], false, p).point == p.point, "stick to the committed route");
assert(planner.Plan(left, Vector(0, 0, 0), [danger]).kind == "hold", "don't approach a goal inside the Witch radius");
assert(planner.Plan(left, right, [{ pos = Vector(0, 0, 110), radius = 160 }]).kind == "direct", "Witch upstairs doesn't block travel");
hallway = true;
assert(planner.Plan(left, right, [danger]).kind == "hold", "no walkable sidestep in a hallway");
hallway = false;

class Human extends Witch {
	function IsDead() { return false; }
	function IsDying() { return false; }
}
class Bot extends Human {
	isBot = true;
}
local fartherHuman = Human(Vector(560, 80, 0));
local forwardHuman = Human(Vector(420, 60, 0));
local rearHuman = Human(Vector(-350, 0, 0));
local travel = Vector(240, 0, 0);
local intent = planner.FollowIntent(left, travel, [rearHuman, fartherHuman, forwardHuman]);
assert(intent && intent.target == forwardHuman, "choose the closest reachable human ahead, not the closer one behind");
assert(planner.FollowIntent(left, travel, [rearHuman, Human(Vector(-400, 0, 0))]) == null, "don't guess among several humans behind us");
local solo = planner.FollowIntent(left, Vector(-160, 0, 0), [forwardHuman]);
assert(solo && solo.weak && solo.target == forwardHuman, "keep a plausible solo follow target while backing up");
hallway = true;
assert(planner.FollowIntent(left, travel, [Human(Vector(-160, 220, 0)), Human(right)]).target.GetOrigin() == right,
	"a closer human without a nav route doesn't win");
hallway = false;

local state = { kind = null, point = null, heading = null };
local bentOrigin = Vector(-280, -170, 0);
local bend = { route = [bentOrigin, Vector(-175, -145, 0), Vector(220, 100, 0)] };
assert(planner.PlanVanilla(bentOrigin, travel, [danger], state) == null, "instantaneous heading alone misses the turn toward the Witch");
local bent = planner.PlanVanilla(bentOrigin, travel, [danger], state, null, true, bend);
assert(bent && bent.kind == "detour" && bent.heading.y > 0, "estimated follow path gives the direction through the bend");
assert(planner.PlanVanilla(left, travel, [danger], state, null, true,
	{ route = [left, Vector(-320, 240, 0), Vector(380, 240, 0)] }) == null, "don't override a follow route that turns before the Witch");
assert(planner.PlanVanilla(left, travel, [danger], state, null, true,
	{ route = [left, Vector(-80, 0, 0), Vector(0, 400, 0)] }) != null, "route test detects upcoming crossings");
assert(planner.PlanVanilla(Vector(-95, 0, 0), travel, [danger], state, null, true,
	{ route = [Vector(-95, 0, 0), Vector(-95, 240, 0), Vector(380, 240, 0)] }) != null, "actual motion still protects against an imminent body crossing");
local regain = planner.PlanVanilla(left, Vector(-160, 0, 0), [danger], state, null, true, solo);
assert(regain && regain.kind == "detour" && regain.heading.x > 0, "use the solo player's side instead of treating retreat velocity as the goal");
assert(planner.PlanVanilla(left, Vector(0, 0, 0), [danger], state, null, true, solo).kind == "detour", "resume moving towards the player when stopped short of the Witch");
local alreadyPast = Vector(95, 0, 0);
assert(planner.PlanVanilla(alreadyPast, Vector(-160, 0, 0), [danger], state, null, true,
	{ route = [alreadyPast, Vector(65, 0, 0)] }) == null, "don't start a second bypass just to reach a teammate on the same side");
assert(planner.PlanVanilla(left, Vector(0, 240, 0), [danger], state) == null, "vanilla movement past the cylinder is not overridden");
p = planner.PlanVanilla(left, Vector(240, 0, 0), [danger], state);
assert(p && p.kind == "detour", "vanilla velocity toward the Witch triggers detour");
assert(planner.PlanVanilla(left, Vector(-80, 0, 0), [danger], p).point == p.point, "override velocity doesn't change the vanilla heading");
local halfway = planner.PlanVanilla(p.point, Vector(0, 0, 0), [danger], p);
assert(halfway && halfway.kind == "detour" && halfway.next > p.next, "advance to the next waypoint instead of releasing at the first sidestep");
assert(planner.PlanVanilla(p.route.top(), Vector(0, 0, 0), [danger], { kind = "detour", point = p.route.top(), heading = p.heading,
	blocker = p.blocker, route = p.route, next = p.route.len() - 1, bypassGoal = p.bypassGoal }) == null, "release vanilla only after passing the Witch");
local wandering = { pos = p.point, radius = 160 };
local paused = planner.PlanVanilla(left, Vector(0, 0, 0), [danger, wandering], p, null, false);
assert(paused.blocked && paused.route == p.route && paused.point == left, "pause a blocked leg without replacing the committed route immediately");
local reroute = planner.PlanVanilla(left, Vector(0, 0, 0), [danger, wandering], p);
assert(reroute && reroute.kind == "detour" && reroute.point != p.point, "replan when a Witch obstructs the committed leg");
hallway = true;
local large = { pos = danger.pos, radius = 320 };
local entry = Vector(-440, 0, 0);
local hold = planner.PlanVanilla(entry, Vector(240, 0, 0), [large], state);
assert(hold.kind == "hold", "only hold if there is no body-width passing lane");
assert(planner.PlanVanilla(entry, Vector(0, 0, 0), [large], hold, null, false).kind == "hold", "a blocked route does not alternate between native follow and retreat");
wallMin = -72;
wallMax = 110;
local pass = planner.PlanVanilla(entry, Vector(240, 0, 0), [large], state);
assert(pass.kind == "detour", "find a pass even though the 300-unit zone spans the hallway");
local last = entry;
local clearance = 999.0;
foreach (point in pass.route)
{
	assert(point.y >= wallMin + 14 && point.y <= wallMax - 14, "leave hull room at walls");
	clearance = Left4Utils.Min(clearance, planner.DistanceToLeg(last, point, large));
	assert(point.x >= last.x - 2, "corridor bypass progresses toward the player instead of backing away");
	last = point;
}
assert(clearance > 72 && clearance < large.radius, "choose the wider wall-side lane, inside the soft zone");
assert(last.x > 0 && !planner.Contains(last, large), "a narrow pass may enter the cylinder but must finish outside on the far side");
local lowerGoal = Vector(440, -48, 0);
local shorterLane = [entry, Vector(0, -56, 0), lowerGoal];
assert(!planner.RouteConflict(shorterLane, planner.BypassCores([large])), "shorter lane is open but close to the Witch");
local safer = planner.Plan(entry, lowerGoal, [large]);
local safeLegs = [entry];
safeLegs.extend(safer.route);
local safety = large.radius;
for (local i = 1; i < safeLegs.len(); i++)
	safety = Left4Utils.Min(safety, planner.DistanceToLeg(safeLegs[i - 1], safeLegs[i], large));
assert(safety > 72 && planner.RouteLength(safeLegs) + planner.RouteLength(safer.tail) > planner.RouteLength(shorterLane),
	"take the wider lane even when the player is nearer to the shorter, riskier lane");
local scriptedPass = planner.Plan(entry, Vector(440, 0, 0), [large]);
assert(scriptedPass.kind == "detour" && scriptedPass.route.len() > 1, "scripted destinations past the Witch can use a narrow bypass too");
assert(planner.Plan(scriptedPass.point, Vector(440, 0, 0), [large], false, scriptedPass).next > 0, "scripted bypass keeps following its waypoint list");
assert(planner.PlanVanilla(Vector(160, 94, 0), Vector(240, 0, 0), [large], state) == null, "outward travel inside soft radius doesn't restart a detour");
hallway = false;
local goal = Vector(390, 30, 0);
local directPass = planner.PlanVanilla(entry, travel, [large], state, null, true, { route = [entry, goal] });
assert(directPass && directPass.kind == "detour" && directPass.bypassGoal == goal, "the graph retains the selected human for the continuation");
local localClearance = 999.0;
last = entry;
foreach (point in directPass.route)
{
	localClearance = Left4Utils.Min(localClearance, planner.DistanceToLeg(last, point, large));
	last = point;
}
assert(localClearance > large.radius && last.x > 0 && !planner.Contains(last, large),
	"prefer the open-room route entirely outside the cylinder to a shortcut toward the player");
local trackedWitch = Witch(large.pos);
local trackedStart = { pos = large.pos, radius = large.radius, ent = trackedWitch };
local committed = planner.PlanVanilla(entry, travel, [trackedStart], state, null, true, { route = [entry, goal] });
local movedWitch = { pos = Vector(0, 18, 0), radius = large.radius, ent = trackedWitch };
local continuing = planner.PlanVanilla(entry, Vector(-80, 0, 0), [movedWitch], committed, null, false,
	{ route = [entry, Vector(420, -60, 0)] });
assert(continuing.route == committed.route && continuing.bypassGoal == goal, "a moving target and a small Witch shift don't regenerate the blue route");

// L-shaped corridor: the goal is left of the only doorway. Reaching the door from
// the entry hall requires temporarily increasing straight-line distance to the goal.
cornerMap = [RectArea(10, -480, 152, -82, 82), RectArea(11, 98, 152, 82, 126), RectArea(12, -80, 152, 126, 480)];
local cornerStart = Vector(-435, 0, 0), cornerGoal = Vector(-65, 155, 0);
local cornerWitch = { pos = Vector(-110, 0, 0), radius = 320 };
local cornerGuide = planner.BuildRoute(cornerStart, cornerGoal, cornerMap[0], cornerMap[2]);
assert(cornerGuide.len() == 4 && cornerGuide[1].x == 125 && cornerGuide[1].y == 82 && cornerGuide[2].y == 126,
	"route follows shared nav openings rather than area centers");
local cornerPass = planner.PlanVanilla(cornerStart, travel, [cornerWitch], state, null, true, { route = cornerGuide });
assert(cornerPass && cornerPass.kind == "detour" && cornerPass.route.top().y > 126 && !planner.Contains(cornerPass.route.top(), cornerWitch),
	"the exit is beyond the corner doorway and outside the cylinder even with the human inside");
assert(cornerPass.tail.top() == cornerGoal || (cornerPass.tail.top() - cornerGoal).Length() < 1, "verified nav continuation reaches the real goal");
local walked = cornerStart, receded = false;
foreach (point in cornerPass.route)
{
	assert(planner.WalkableLeg(null, walked, point, NavMesh.GetNearestNavArea(walked, 20, true, false),
		NavMesh.GetNearestNavArea(point, 20, true, false), planner.BypassCores([cornerWitch])), "each forced leg fits through the nav corridor");
	local leg = point - walked, direct = cornerGoal - cornerStart;
	if ((point - cornerGoal).Length() > (walked - cornerGoal).Length() + 8 ||
		leg.x * direct.x + leg.y * direct.y < -8 * direct.Length())
		receded = true;
	walked = point;
}
assert(receded, "allow moving away from the goal to line up with the only door");
local cornerOrder = planner.Plan(cornerStart, cornerGoal, [cornerWitch]);
assert(cornerOrder.kind == "detour" && cornerOrder.route.top().y > 126, "scripted travel uses the same doorway corridor");

local acrossWall = Human(cornerGoal);
local downHall = Human(Vector(35, 0, 0));
local targetChoices = [acrossWall, downHall];
assert((acrossWall.pos - cornerStart).Length() < (downHall.pos - cornerStart).Length() &&
	planner.RouteLength(cornerGuide) > (downHall.pos - cornerStart).Length(), "test's closer human requires the longer nav route");
assert(planner.FollowIntent(cornerStart, travel, targetChoices).target == downHall, "choose the shortest nav route, not the human closer through the wall");
assert(planner.RecoverFollowIntent(cornerStart, targetChoices, null).target == downHall, "recovery fallback also chooses by nav-route length");
assert(planner.RecoverFollowIntent(cornerStart, targetChoices, acrossWall).target == acrossWall, "recovery still keeps an existing reachable target");
cornerMap = null;

// A calm Witch admits only one bot at a time.
Left4Bots.Settings.witch_avoidance_radius = 300;
local trafficWitch = Witch(large.pos);
Left4Bots.Witches[9] <- trafficWitch;
local first = Bot(entry), second = Bot(Vector(-470, 0, 0));
Left4Bots.Survivors[1] <- first;
Left4Bots.L4D1Survivors[2] <- second;
hallway = true;
local firstDangers = planner.Observe(first, first.pos, 0.0, {}, null);
local firstPass = planner.PlanVanilla(first.pos, travel, firstDangers, state);
assert(firstPass.kind == "detour" && !firstDangers[0].closed);
planner.UpdatePass(first, first.pos, firstPass, firstDangers, 0.0);
assert(planner.GetPass(first, 9) && first in walkButtons, "a forced leg aimed through the cylinder starts walking before entry");
witchRage = 0.24;
local secondDangers = planner.Observe(second, second.pos, 0.1, {}, null);
local secondPlan = planner.PlanVanilla(second.pos, travel, secondDangers, state);
assert(secondDangers[0].closed && secondPlan.kind == "hold", "a second bot queues below the cutoff while the first approaches");
planner.UpdatePass(second, second.pos, secondPlan, secondDangers, 0.1);
assert(planner.GetPass(first, 9) && !planner.GetPass(second, 9), "a waiting bot can't take over the first bot's reservation");
assert(!planner.Observe(first, first.pos, 0.14, {}, null)[0].closed, "the lane stays open for the owner below the cutoff");
witchRage = 0.25;
local angryForOwner = planner.Observe(first, first.pos, 0.15, {}, null);
assert(angryForOwner[0].closed, "an escalated Witch revokes entry even for the reservation owner");
local insideIndex = -1;
foreach (i, point in firstPass.route)
	if (insideIndex < 0 && planner.Contains(point, angryForOwner[0]))
		insideIndex = i;
assert(insideIndex >= 0 && insideIndex + 1 < firstPass.route.len(), "test pass has waypoints inside and beyond the cylinder");
firstPass.next = insideIndex;
firstPass.point = firstPass.route[insideIndex];
first.pos = insideIndex > 0 ? firstPass.route[insideIndex - 1] : entry;
local waiting = planner.PlanVanilla(first.pos, travel, angryForOwner, firstPass, first, false);
assert(waiting && waiting.blocked && waiting.point == first.pos, "stop the committed leg if the Witch startles before entry");
first.pos = firstPass.route[insideIndex];
firstPass.next = insideIndex + 1;
local duringPass = planner.Observe(first, first.pos, 0.16, {}, null);
assert(duringPass[0].angry && duringPass[0].committedInside && !duringPass[0].closed, "rage closes entry without revoking the inside owner's pass");
local finishPass = planner.PlanVanilla(first.pos, travel, duringPass, firstPass, first, false);
assert(finishPass && finishPass.route == firstPass.route && !finishPass.blocked && finishPass.point != first.pos,
	"the inside owner continues its original route instead of holding or backing out");
local turnedHuman = Human(entry);
local whileCrossing = planner.RecoverFollowIntent(first.pos, [turnedHuman], turnedHuman);
local stillPassing = planner.PlanVanilla(first.pos, travel, duringPass, firstPass, first, false, whileCrossing);
assert(stillPassing && stillPassing.route == firstPass.route, "a new safe player position can't interrupt an admitted pass already inside");
local retargetedOrder = planner.Plan(first.pos, entry, duringPass, true, firstPass, first);
assert(retargetedOrder.route == firstPass.route && !retargetedOrder.blocked && retargetedOrder.point != first.pos,
	"a changed scripted destination cannot replace the admitted crossing before exit");
local lostOrder = planner.Plan(first.pos, first.pos, duringPass, true, null, first);
assert(lostOrder.kind == "detour" && lostOrder.point != first.pos && !planner.Contains(lostOrder.route.top(), duringPass[0]),
	"if the old route is lost inside, move to a reachable exit instead of holding");
local narrowMin = wallMin, narrowMax = wallMax;
wallMin = first.pos.y - 2;
wallMax = first.pos.y + 2;
assert(planner.Plan(first.pos, first.pos, duringPass, true, null, first).kind == "yield" &&
	planner.PlanVanilla(first.pos, Vector(0, 0, 0), duringPass, state, first) == null,
	"with no checked exit, give back movement instead of targeting the bot's current position");
wallMin = narrowMin;
wallMax = narrowMax;
planner.UpdatePass(first, first.pos, finishPass, duringPass, 0.16);
assert(first in walkButtons, "reserved bot walks inside when the Witch has no target");
assert(planner.Observe(second, second.pos, 0.17, {}, null)[0].closed, "the other bot stays outside at the cutoff");
local paceCommands = commands.len();
witchWanderRage = 0.70;
witchLookTarget = second;
planner.UpdatePass(first, first.pos, finishPass, planner.Observe(first, first.pos, 0.171, {}, null), 0.171);
assert(first in walkButtons, "high rage toward another survivor does not make the crossing bot run");
witchWanderRage = 0.0;
witchLookTarget = first;
planner.UpdatePass(first, first.pos, finishPass, planner.Observe(first, first.pos, 0.172, {}, null), 0.172);
assert(!(first in walkButtons) && planner.GetPass(first, 9), "run when the Witch looks at the crossing bot, without revoking its pass");
witchLookTarget = null;
planner.UpdatePass(first, first.pos, finishPass, planner.Observe(first, first.pos, 0.173, {}, null), 0.173);
assert(first in walkButtons && commands.len() == paceCommands, "resume walking when the Witch looks away without resending MOVE");
Left4Bots.Settings.witch_avoidance_walk = 0;
planner.UpdatePass(first, first.pos, finishPass, planner.Observe(first, first.pos, 0.174, {}, null), 0.174);
assert(!(first in walkButtons) && planner.GetPass(first, 9), "disabling walk doesn't change the crossing lease");
Left4Bots.Settings.witch_avoidance_walk = 1;
first.pos = finishPass.route.top();
local afterPass = planner.Observe(first, first.pos, 0.18, {}, null);
assert(!planner.Contains(first.pos, afterPass[0]) && !afterPass[0].committedInside && afterPass[0].closed,
	"commit until outside, then deny re-entry even to the former owner");
witchRage = 0.0;
planner.ReleasePass(first);
assert(!planner.GetPass(first, 9), "the owner's lease clears when released");
planner.SetCrossingWalk(second, true);
planner.ReleasePass(second);
assert(!(second in walkButtons), "releasing a pass clears the walk button we forced");
Left4Utils.PlayerForceButton(second, BUTTON_WALK);
planner.SetCrossingWalk(second, true);
planner.ReleasePass(second);
assert(second in walkButtons, "don't clear a walk button forced by something else");
Left4Utils.PlayerUnForceButton(second, BUTTON_WALK);
first.pos = Vector(0, 90, 0);
assert(planner.Observe(second, second.pos, 0.2, {}, null)[0].closed, "actual occupancy blocks entry even after a pass is released");
first.pos = Vector(500, 0, 0);
local clearDangers = planner.Observe(second, second.pos, 0.3, {}, null);
assert(!clearDangers[0].closed && planner.PlanVanilla(second.pos, travel, clearDangers, state).kind == "detour",
	"the next bot can cross once the calm cylinder is clear");
witchWanderRage = 0.25;
secondDangers = planner.Observe(second, second.pos, 0.4, {}, null);
assert(secondDangers[0].angry && secondDangers[0].closed && planner.PlanVanilla(second.pos, travel, secondDangers, state).kind == "hold", "never use the inside lane of an angry Witch");
assert(!planner.RouteConflict([Vector(-270, 0, 0), entry], planner.BypassCores(secondDangers), true), "an occupant can still leave an angry Witch's cylinder");
witchRage = 0.0;
witchWanderRage = 0.0;
hallway = false;
Left4Bots.Survivors.clear();
Left4Bots.L4D1Survivors.clear();
Left4Bots.Witches.clear();
Left4Bots.Settings.witch_avoidance_radius = 140;

local seen = {};
Left4Bots.Witches[1] <- Witch(danger.pos);
assert(planner.Observe(null, left, 0.0, seen, null).len() == 1);
visibility = false;
assert(planner.Observe(null, left, 0.5, seen, null).len() == 1, "brief occlusion retains last seen position");
assert(planner.Observe(null, left, 1.5, seen, null).len() == 0, "stale sighting expires");
local near = Vector(-235, 0, 0);
assert(planner.Observe(null, Vector(near.x, 0, 110), 1.6, {}, null).len() == 0, "proximity alone does not register a Witch on another floor");
local nearDangers = planner.Observe(null, near, 1.7, {}, null);
assert(nearDangers.len() == 1, "a calm Witch with no successful trace is still detected nearby");
assert(planner.PlanVanilla(near, Vector(45, 0, 0), nearDangers, state) != null, "slow vanilla approaches trigger before entering the radius");
assert(planner.Plan(near, right, nearDangers).kind == "detour", "orders avoid a nearby calm Witch even without a successful trace");
witchRage = 1.0;
witchBurning = 1;
assert(planner.Observe(null, near, 1.8, {}, null).len() == 0, "a fully startled Witch is excluded even if burning");
witchRage = 0.0;
witchBurning = 0;
assert(planner.Observe(null, near, 1.9, seen, Left4Bots.Witches[1]).len() == 0, "explicit crown target is ignored even at close range");
visibility = true;

// A Witch moving across the route should matter before her current ring reaches it.
{
	local moving = Witch(Vector(0, 235, 0));
	Left4Bots.Witches[1] = moving;
	local sightings = {};
	local firstSight = planner.Observe(null, left, 2.0, sightings, null);
	assert(!firstSight[0].forecast && planner.Plan(left, right, firstSight).kind == "direct");
	moving.pos = Vector(0, 190, 0);
	local incoming = planner.Observe(null, left, 2.3, sightings, null);
	assert(!planner.CrossesCylinder(left, right, incoming[0], false) && planner.Crosses(left, right, incoming[0]),
		"the projected wander step blocks an otherwise clear crossing");
	assert(!planner.Contains(Vector(0, 0, 0), incoming[0]), "forecast overlap does not count as current occupancy");
	assert(!planner.Crosses(Vector(-320, 0, 110), Vector(320, 0, 110), incoming[0]), "forecast stays on the Witch's floor");
	local bypass = planner.Plan(left, right, incoming);
	assert(bypass.kind == "detour", "a scripted approach detours before the Witch reaches it");
	moving.pos = Vector(0, 235, 0);
	local receding = planner.Observe(null, left, 2.6, sightings, null);
	assert(planner.Plan(left, right, receding, false, bypass).kind == "direct", "discard a safe but obsolete bypass when the Witch turns away");
	local still = planner.Observe(null, left, 2.9, sightings, null);
	assert(!still[0].forecast, "a stationary Witch has no motion envelope");
	moving.pos = Vector(0, 215, 0);
	assert(planner.Observe(null, left, 3.2, sightings, null)[0].forecast);
	visibility = false;
	moving.pos = Vector(0, 280, 0);
	local occluded = planner.Observe(null, left, 3.5, sightings, null);
	assert(occluded[0].pos.y == 215 && !occluded[0].forecast, "occlusion retains position but not motion");
	visibility = true;
	assert(!planner.Observe(null, left, 3.8, sightings, null)[0].forecast, "reacquire without inferring motion across the visibility gap");

	local probeStart = Vector(-85, 0, 0);
	moving.pos = Vector(0, 100, 0);
	sightings.clear();
	planner.Observe(null, probeStart, 4.0, sightings, null);
	moving.pos = Vector(0, 70, 0);
	local probeDangers = planner.Observe(null, probeStart, 4.25, sightings, null);
	local stationary = { pos = moving.pos, radius = 160, closed = false };
	assert(planner.CheckProbe(probeStart, travel, stationary, [stationary]),
		"the stationary body would leave room for the probe");
	assert(!planner.CheckProbe(probeStart, travel, probeDangers[0], probeDangers),
		"reject a native crossing that would meet the Witch's projected body");
	Left4Bots.Witches[1] = Witch(danger.pos);
}

// Pace is based on posture, not motion, and is independent of route reservation.
{
	local bot = Bot(Vector(-180, 0, 0));
	local witch = Witch(danger.pos);
	local seated = { ent = witch, pos = witch.pos, radius = danger.radius };
	foreach (kind in ["detour", "hold", "probe"])
	{
		local plan = { kind = kind, point = right, blocker = seated };
		witch.activity = "ACT_TERROR_WITCH_ANGRY";
		planner.ApplyWalkPace(bot, bot.pos, plan, [seated], 4.4);
		assert(bot in walkButtons, "a seated Witch still forces a walking pace");
		foreach (standing in ["ACT_TERROR_WITCH_WANDER_IDLE", "ACT_TERROR_WITCH_WANDER_WALK", "ACT_TERROR_WITCH_STAND"])
		{
			witch.activity = standing;
			planner.ApplyWalkPace(bot, bot.pos, plan, [seated], 4.5);
			assert(!(bot in walkButtons), "standing or wandering releases forced walking even while the avoidance plan is active");
		}
	}
}

// Enum constants are local to their source file in standalone Squirrel.
local moveType = { None = 0, Order = 2, HighPriority = 6 };
local scope = {
	L4B = Left4Bots, UserId = 1, self = { GetVelocity = @() Vector(240, 0, 0), GetPlayerName = @() "bot", IsValid = @() true, IsDead = @() false, IsDying = @() false },
	Origin = near, CurTime = 1.0, MoveType = moveType.None, Paused = 0, Waiting = false,
	CanReset = true, DelayedReset = false, NeedMove = 0, NextMoveTime = 0, MovePos = null, MovePosReal = null,
	MoveEnt = null, PickupMoveEnt = null, PickupMoveTime = 0, PickupMoveDist = -1,
	CurrentOrder = null, WitchMovePlan = null, WitchSightings = {},
	WitchVanilla = { kind = null, point = null, heading = null, nextCheck = 0.0, nextMove = 0.0 }
};
foreach (name in ["BotThink_WitchVanilla", "BotReset", "BotMoveReset", "BotMoveTo", "BotUsesWitchAvoidance", "BotPlanWitchMove"])
	scope[name] <- Left4Bots.AIFuncs[name];
visibility = false;
Left4Bots.Settings.witch_avoidance_debug_duration = 0.6;
scope.BotThink_WitchVanilla();
assert(commands.len() == 1 && scope.WitchVanilla.kind == "detour");
assert(lines[0].a.x == 160 && lines[0].a.z == lines[31].b.z, "draw a horizontal ring at the padded radius");
assert(lines[0].a == lines[31].b, "the safety ring closes");
assert(lines[32].a.x == near.x && lines[32].b.y == commands.top().y && lines[32].color.z == 255, "draw the actual forced MOVE");
assert(lines[33].a.x == planner.BypassBodyClearance && lines[33].color.y == 160, "draw the smaller solid body-clearance ring");
assert(lines.len() == 65 + scope.WitchVanilla.route.len() - 1 + Left4Utils.Min(10, scope.WitchVanilla.tail.len() - 1),
	"draw the remaining forced legs and the start of the verified nav continuation");
assert(markers.len() == 2 && markers.top().color.y == 255, "mark the far-side exit");
planner.DrawFollowTarget(forwardHuman);
assert(markers.top().pos.x == forwardHuman.GetOrigin().x && markers.top().color.z == 255, "mark the estimated human target");
planner.DrawForcedMove(left, left, "hold");
assert(markers.top().radius == 12 && markers.top().color.z == 40, "stationary holds get a visible yellow marker");
Left4Bots.Settings.witch_avoidance_debug_duration = 0.0;
local lineCount = lines.len();
planner.DrawForcedMove(left, right, "detour");
assert(lines.len() == lineCount, "zero duration hides forced movement");
scope.MoveType = moveType.HighPriority;
scope.BotMoveTo(Vector(-400, 0, 0));
assert(commands.len() == 2 && scope.WitchVanilla.kind == null && scope.MovePosReal.x == -400, "emergency MOVE preempts vanilla guard");
scope.MoveType = moveType.Order;
scope.CurrentOrder = { OrderType = "goto", DestPos = right, DestEnt = null };
scope.BotMoveTo(right, true);
assert(scope.MovePos == right && scope.WitchMovePlan.kind == "detour" && scope.MovePosReal != right, "scripted waypoint preserves the order destination");
local scriptedCount = commands.len();
scope.BotMoveTo(right);
scope.CurTime += 0.6;
local shiftedGoal = right + Vector(10, 0, 0);
scope.BotMoveTo(shiftedGoal);
assert(commands.len() == scriptedCount && scope.MovePos == shiftedGoal, "neither the next think nor a small goal update resends a scripted waypoint");
scope.MoveType = moveType.None;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "detour");
local activeRoute = scope.WitchVanilla.route;
local commandCount = commands.len();
scope.Origin = scope.Origin + (scope.WitchVanilla.point - scope.Origin) * 0.25;
scope.CurTime += 0.35;
Left4Bots.Witches[1].pos = Vector(0, 16, 0);
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.route == activeRoute, "the live think keeps the same route across updates when the bot is making progress");
assert(commands.len() == commandCount, "continued movement does not resend the waypoint after the old refresh interval");
scope.Origin = scope.WitchVanilla.point;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.next == 1 && commands.len() == commandCount + 1, "send the next waypoint once on arrival");
scope.CurTime += 0.35;
scope.BotThink_WitchVanilla();
assert(commands.len() == commandCount + 1, "don't resend the second waypoint either");
Left4Bots.Witches.clear();
scope.BotThink_WitchVanilla();
assert(commands.top() == "reset" && scope.WitchVanilla.kind == null, "clear an active override when the Witch disappears");

// Both movement owners should act on a live wander sample and drop the detour on a turn.
{
	local moving = Witch(Vector(0, 235, 0));
	moving.activity = "ACT_TERROR_WITCH_WANDER_WALK";
	Left4Bots.Witches[1] <- moving;
	local human = Human(right);
	Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [human];
	visibility = true;
	scope.WitchSightings.clear();
	scope.Origin = near;
	scope.CurTime += 1.0;
	scope.BotThink_WitchVanilla();
	assert(!scope.WitchVanilla.kind, "vanilla follows freely before the Witch moves toward the route");
	moving.pos = Vector(0, 190, 0);
	scope.CurTime += 0.30;
	scope.BotThink_WitchVanilla();
	assert(scope.WitchVanilla.kind == "detour" && !(scope.self in walkButtons),
		"vanilla detours before the moving Witch crosses the route without forcing walk");
	moving.pos = Vector(0, 235, 0);
	scope.CurTime += 0.30;
	scope.BotThink_WitchVanilla();
	assert(!scope.WitchVanilla.kind && commands.top() == "reset", "vanilla resumes without finishing an obsolete detour");

	scope.MoveType = moveType.Order;
	scope.WitchSightings.clear();
	scope.BotMoveTo(right, true);
	assert(scope.WitchMovePlan.kind == "direct");
	moving.pos = Vector(0, 190, 0);
	scope.CurTime += 0.31;
	scope.BotMoveTo(right);
	assert(scope.WitchMovePlan.kind == "detour" && scope.MovePosReal != right && !(scope.self in walkButtons),
		"scripted MOVE replaces the now-unsafe direct command without forcing walk");
	moving.pos = Vector(0, 218, 0);
	scope.CurTime += 0.14;
	assert(scope.CurTime < scope.WitchMovePlan.nextCheck, "fixture changes the blocker before the planned recheck");
	scope.BotMoveTo(right);
	assert(scope.WitchMovePlan.kind == "direct" && scope.MovePosReal == right && commands.top() == right,
		"a moving blocker invalidates the scripted cache and the original MOVE resumes");
	scope.BotMoveReset();
	scope.MoveType = moveType.None;
	scope.WitchSightings.clear();
	Left4Bots.Witches.clear();
	Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [];
}

// Regression: a stationary hold must not retry the original player's position forever.
// Exercise both sides of the cylinder and both single- and multi-human target selection.
visibility = true;
Left4Bots.Settings.witch_avoidance_radius = 300;
Left4Bots.Witches[1] <- Witch(large.pos);
hallway = true;
witchRage = 0.25;
foreach (side in [-1, 1])
{
	local followHuman = Human(Vector(-side * 430, 0, 0));
	local other = Human(Vector(-side * 750, 0, 0));
	local humans = side < 0 ? [followHuman] : [followHuman, other];
	Left4Bots.GetOtherAliveHumanSurvivors = @(userid) humans;
	local approach = Vector(-side * 240, 0, 0);
	scope.self.GetVelocity = @() approach;
	scope.Origin = Vector(side * 430, 0, 0);
	scope.CurTime += 1;
	scope.BotThink_WitchVanilla();
	assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.followTarget == followHuman && scope.self in walkButtons,
		"wait outside the closed cylinder at walk pace with the human on the opposite side");

	nearbyCommons = 3;
	scope.CurTime += 0.4;
	scope.BotThink_WitchVanilla();
	assert(!scope.WitchVanilla.kind && commands.top() == "reset" && !(scope.self in walkButtons),
		"three nearby commons release the outside hold and unforce walk");
	local duringCombat = commands.len();
	scope.CurTime += 0.4;
	scope.BotThink_WitchVanilla();
	assert(commands.len() == duringCombat, "don't reacquire the hold while the threat persists");
	nearbyCommons = 0;
	scope.CurTime += 0.4;
	scope.BotThink_WitchVanilla();
	assert(scope.WitchVanilla.kind == "hold" && scope.self in walkButtons, "resume the walking hold when the area is clear");

	scope.self.GetVelocity = @() Vector(0, 0, 0);
	followHuman.pos = Vector(-side * 625, 0, 0);
	scope.CurTime += 0.4;
	scope.BotThink_WitchVanilla();
	assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.bypassGoal == followHuman.pos,
		"waiting still updates the goal but doesn't enter a closed lane");

	followHuman.pos = Vector(side * 475, 0, 0);
	scope.CurTime += 0.4;
	local before = commands.len();
	scope.BotThink_WitchVanilla();
	assert(!scope.WitchVanilla.kind && commands.len() == before + 1 && commands.top() == "reset",
		"the live bot stops holding as soon as its player's new route is safe");
}
// Being outside on the safe side can make the human behind the bot's current
// velocity the better follow target. Don't keep a hold for the old heading.
local past = Vector(430, 0, 0);
local across = Human(Vector(-540, 0, 0));
local sameSide = Human(Vector(535, 0, 0));
local nearbyHumans = [across];
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) nearbyHumans;
scope.Origin = past;
scope.self.GetVelocity = @() Vector(-240, 0, 0);
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.followTarget == across,
	"fixture holds while the only human is across the closed cylinder");
nearbyHumans.append(sameSide);
scope.CurTime += 0.4;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && !(scope.self in walkButtons), "release when a closer human is reachable on the bot's side");
local beforeSafeSide = commands.len();
scope.CurTime += 0.4;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && commands.len() == beforeSafeSide,
	"don't start another hold merely because velocity is aimed toward the Witch");
local closed = planner.Observe(scope.self, scope.Origin, scope.CurTime, {}, null);
local stale = { kind = "detour", blocked = true, point = past, route = [entry], next = 0,
	heading = Vector(-240, 0, 0), blocker = closed[0], bypassGoal = sameSide.pos, tail = [sameSide.pos] };
assert(planner.Plan(past, sameSide.pos, closed, false, stale, scope.self).kind == "direct",
	"the current safe scripted route takes precedence over a blocked old leg");

visibleTank = true;
assert(planner.ShouldYieldHold(scope.self, entry, [large]), "a visible Tank releases an outside hold");
assert(!planner.ShouldYieldHold(scope.self, large.pos, [large]), "don't release a bot already inside the cylinder");
visibleTank = false;

scope.MoveType = moveType.Order;
scope.CurrentOrder = { OrderType = "goto", DestPos = right, DestEnt = null };
scope.Origin = entry;
scope.CurTime += 1;
scope.BotMoveTo(right, true);
assert(scope.WitchMovePlan.kind == "hold" && scope.MovePosReal && scope.self in walkButtons, "scripted Witch holds also walk");
visibleSpecial = true;
scope.CurTime += 0.7;
scope.BotMoveTo(right);
assert(scope.WitchMovePlan.combatYield && scope.MovePos == right && !scope.MovePosReal &&
	commands.top() == "reset" && !(scope.self in walkButtons), "yield scripted movement to a visible special without dropping the order");
local scriptedCombat = commands.len();
scope.CurTime += 0.7;
scope.BotMoveTo(right);
assert(commands.len() == scriptedCombat, "don't issue scripted MOVEs during combat yield");
visibleSpecial = false;
scope.CurTime += 0.7;
scope.BotMoveTo(right);
assert(!scope.WitchMovePlan.combatYield && scope.MovePosReal && scope.self in walkButtons, "scripted hold resumes after the special is gone");
witchRage = 0.99;
assert(!planner.IsStartled(Left4Bots.Witches[1]), "high but partial rage still uses the cylinder");
witchRage = 1.0; // The rage meter can reach full before the chase flag is observed.
scope.CurTime += 0.01; // Still within the hold cache interval.
scope.BotMoveTo(right);
assert(scope.WitchMovePlan.kind == "direct" && scope.MovePosReal == right && !(scope.self in walkButtons),
	"full rage cancels a cached scripted hold even without the chase flag");

wallMin = -72;
wallMax = 110;
witchRage = 0.0;
local beyond = Vector(440, 0, 0);
scope.CurrentOrder.DestPos = beyond;
scope.CurTime += 1;
scope.BotMoveTo(beyond, true);
local crossing = scope.WitchMovePlan.route;
assert(crossing && planner.GetPass(scope.self, 1), "scripted order reserves the crossing");
foreach (point in crossing)
	if (planner.Contains(point, large))
	{
		scope.Origin = point;
		break;
	}
assert(planner.Contains(scope.Origin, large));
scope.self.GetOrigin <- @() scope.Origin;
scope.Time <- @() scope.CurTime;
Left4Bots.BotOrderToString <- @(order) order.OrderType;
scope.BotCancelCurrentOrder <- Left4Bots.AIFuncs.BotCancelCurrentOrder;
local beforeCancel = commands.len();
scope.BotCancelCurrentOrder();
assert(!scope.CurrentOrder && commands.len() == beforeCancel && scope.WitchMovePlan.route == crossing,
	"cancelling an order inside doesn't reset its crossing MOVE");
witchRage = 0.30;
scope.CurTime += 0.2;
scope.BotMoveTo(scope.MovePos);
assert(scope.WitchMovePlan.route == crossing && !scope.WitchMovePlan.blocked && scope.MovePosReal != scope.Origin,
	"a cancelled scripted order still advances through the cylinder as rage rises");
local chased = Left4Bots.Witches[1];
local sightings = {};
assert(planner.Observe(scope.self, scope.Origin, scope.CurTime, sightings, null).len() == 1 &&
	planner.HasInsidePass(scope.self, scope.Origin, scope.CurTime), "an escalated but unstartled Witch still has a cylinder");
chasingWitch = chased;
assert(!planner.HasInsidePass(scope.self, scope.Origin, scope.CurTime) && !planner.InsideLiveCylinder(scope.Origin),
	"chasing immediately stops the inside-pass override");
assert(planner.Observe(scope.self, scope.Origin, scope.CurTime, sightings, null, chased).len() == 0 &&
	sightings.len() == 0 && !planner.GetPass(scope.self, 1), "a chase invalidates both cached sightings and leases");
chasingWitch = null;
witchWanderRage = 1.0;
assert(planner.Observe(scope.self, scope.Origin, scope.CurTime, sightings, null, chased).len() == 0,
	"full wandering rage also bypasses the planner without the chase flag");
witchWanderRage = 0.0;

scope.MoveType = moveType.None;
scope.Origin = entry;
local beyondWitch = Human(beyond);
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [beyondWitch];
scope.self.GetVelocity = @() travel;
wallMin = -38;
wallMax = 38;
chasingWitch = null;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.self in walkButtons, "fixture starts in a vanilla walking hold");
chasingWitch = chased;
scope.CurTime += 0.01;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && commands.top() == "reset" && !(scope.self in walkButtons),
	"a chase releases the vanilla hold immediately rather than refreshing its MOVE");

chasingWitch = null;
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [sameSide];
scope.Origin = past;
local currentDangers = planner.Observe(scope.self, past, scope.CurTime, {}, null);
local currentBlocker = currentDangers[0];
assert(!planner.CanResumeFollow(past, { route = [past, large.pos, sameSide.pos] }, currentBlocker, currentDangers),
	"same-side endpoints alone are not enough when the route still crosses the cylinder");
assert(!planner.CanResumeFollow(Vector(250, 0, 0), { route = [Vector(250, 0, 0), sameSide.pos] }, currentBlocker, currentDangers),
	"do not hand off before the bot actually exits the cylinder");

local later = Vector(750, 0, 0);
foreach (mode in ["progressing", "arrived", "stalled"])
{
	local leg = mode == "arrived" ? past : Vector(650, 0, 0);
	scope.CurTime += 1.5;
	scope.WitchVanilla = { kind = "detour", blocked = false, blocker = currentBlocker, followTarget = sameSide,
		heading = travel, point = leg, next = 0, route = [leg, later], bypassGoal = sameSide.pos, tail = [later, sameSide.pos],
		nextCheck = 0.0, nextIntentCheck = 0.0, movePending = false, nextMove = 0.0,
		progressDistance = (past - leg).Length(), progressAt = mode == "stalled" ? scope.CurTime - 2.0 : scope.CurTime };
	local beforeRejoin = commands.len();
	scope.BotThink_WitchVanilla();
	if (mode == "progressing")
		assert(scope.WitchVanilla.kind == "detour" && commands.len() == beforeRejoin, "don't interrupt a running leg on the far side");
	else
		assert(!scope.WitchVanilla.kind && commands.len() == beforeRejoin + 1 && commands.top() == "reset",
			"hand back to vanilla after arrival or an expired leg, instead of sending the remaining waypoint");
}

// No override yet: a bot on the safe side can still be turning toward the Witch.
// With open floor, the false trigger can issue a detour rather than a hold.
hallway = false;
scope.Origin = Vector(345, 0, 0);
local inward = Vector(-240, 0, 0);
scope.self.GetVelocity = @() inward;
local sideDangers = planner.Observe(scope.self, scope.Origin, scope.CurTime, {}, null);
local clearFollow = planner.FollowIntent(scope.Origin, inward, [sameSide]);
assert(clearFollow && planner.PlanVanilla(scope.Origin, inward, sideDangers, state, scope.self, true, clearFollow) == null,
	"a clear same-side nav route takes priority over an inward velocity sample");
local wrongFollow = planner.FollowIntent(scope.Origin, inward, [across, sameSide]);
assert(wrongFollow.target == across && planner.PlanVanilla(scope.Origin, inward, sideDangers, state, scope.self, true, wrongFollow).kind == "detour",
	"fixture can produce real waypoints when it only considers the human across the Witch");
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [across, sameSide];
scope.CurTime += 1;
local beforeDetour = commands.len();
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && commands.len() == beforeDetour,
	"check for a closer, reachable same-side human before sending the first detour waypoint");

// Move the bot off an old hold point that it can't get back to. Opening the
// lane before the periodic retry should still start a route from where it is.
hallway = true;
wallMin = -72;
wallMax = 110;
witchRage = 0.25;
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [beyondWitch];
scope.self.GetVelocity = @() travel;
scope.Origin = entry;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.blockerClosed, "closed corridor starts a hold");
local originalHold = scope.WitchVanilla.point;
local regularRetry = scope.WitchVanilla.retryAt;
playerClipWall = -430;
scope.Origin = Vector(-415, 0, 0);
scope.CurTime += 0.18;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && (scope.WitchVanilla.point - scope.Origin).Length() < 1 && scope.Origin != originalHold,
	"don't force the bot back to an unreachable hold point");
// The bot can also be nudged again between the last hold and the lane reopening.
scope.Origin = Vector(-406, 0, 0);
witchRage = 0.24;
scope.CurTime += 0.18;
local beforeOpening = commands.len();
scope.BotThink_WitchVanilla();
assert(scope.CurTime < regularRetry && scope.WitchVanilla.kind == "detour" &&
	commands.len() == beforeOpening + 1 && commands.top().x > scope.Origin.x,
	"retry immediately from the bot's current position when the lane opens, without going back to the marker");

// Scripted travel also retries from its current position, independent of the marker.
playerClipWall = null;
scope.MoveType = moveType.Order;
scope.CurrentOrder = { OrderType = "goto", DestPos = beyond, DestEnt = null };
witchRage = 0.25;
scope.Origin = entry;
scope.CurTime += 1;
scope.BotMoveTo(beyond, true);
assert(scope.WitchMovePlan.kind == "hold", "scripted corridor starts a hold");
playerClipWall = -430;
scope.Origin = Vector(-415, 0, 0);
witchRage = 0.24;
scope.CurTime += 0.7;
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.kind == "detour" && scope.MovePosReal.x > scope.Origin.x,
	"resume the scripted crossing even if the old hold point could never be reached");

// If a hold loses its footing, reset once rather than sending an invalid MOVE.
playerClipWall = null;
scope.WitchMovePlan = null;
witchRage = 0.25;
scope.Origin = entry;
scope.CurTime += 1;
scope.BotMoveTo(beyond, true);
assert(planner.IsHolding(scope.WitchMovePlan) && scope.MovePosReal, "scripted bot starts with a valid stationary MOVE");
groundGap = [-470, -410];
scope.CurTime += 0.05;
local beforeBadOrderHold = commands.len();
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.holdYield && scope.MovePos == beyond && !scope.MovePosReal &&
	commands.len() == beforeBadOrderHold + 1 && commands.top() == "reset", "invalidate a cached scripted hold without dropping the order");
scope.CurTime += 0.05;
scope.BotMoveTo(beyond, true);
assert(commands.len() == beforeBadOrderHold + 1, "don't resend an unsupported scripted hold, even on a forced refresh");
groundGap = null;
witchRage = 0.24;
scope.CurTime += 0.7;
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.kind == "detour" && scope.MovePosReal, "try the crossing after a scripted hold yields");

scope.BotReset();
scope.MoveType = moveType.None;
witchRage = 0.25;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && !scope.WitchVanilla.holdYield, "vanilla bot starts with a valid stationary MOVE");
groundGap = [-470, -410];
scope.CurTime += 0.125; // The MOVE refresh is due before the next full route check.
local beforeBadVanillaHold = commands.len();
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.holdYield && !(scope.self in walkButtons) &&
	commands.len() == beforeBadVanillaHold + 1 && commands.top() == "reset", "recheck footing before refreshing a stationary MOVE");
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(commands.len() == beforeBadVanillaHold + 1, "keep checking the lane without resending invalid MOVEs or RESETs");
groundGap = null;
witchRage = 0.24;
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "detour" && commands.len() == beforeBadVanillaHold + 2,
	"the vanilla planner still retries a crossing after giving up an invalid hold");

// A bot that slips into a closed cylinder must not be released back into it
// simply because it reached the end of its emergency exit route.
scope.BotReset();
witchRage = 0.25;
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [across];
scope.self.GetVelocity = @() inward;
scope.Origin = Vector(310, 0, 0);
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "detour" && scope.WitchVanilla.exitOnly && scope.self in walkButtons,
	"an unreserved bot already inside leaves at walking pace");
scope.Origin = scope.WitchVanilla.route.top();
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.point.x >= large.radius + planner.HoldMargin &&
	commands.top() != "reset", "hold outside after escaping when the follow route still leads through the closed cylinder");

scope.Origin = Vector(325, 0, 0);
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.WitchVanilla.point.x >= large.radius + planner.HoldMargin,
	"a reachable hold leaves a buffer instead of pinning the bot right on the boundary");
groundGap = [316, 335];
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.holdYield && commands.top() == "reset" && scope.self in walkButtons,
	"even with no grounded point for a MOVE, the bot does not run into the ring");
groundGap = null;
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && !scope.WitchVanilla.holdYield && commands.top() != "reset",
	"resume holding as soon as a safe outside point is available");

scope.BotReset();
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [sameSide];
scope.self.GetVelocity = @() travel;
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && scope.self in walkButtons,
	"a bot following vanilla near the boundary walks without an unnecessary forced waypoint");
Left4Bots.Witches.clear();
scope.BotThink_WitchVanilla();
assert(!(scope.self in walkButtons), "walking is released when the last Witch disappears even without an active override");

// The native nav route crosses level ground around the Witch, then climbs a
// ledge far downstream. Witch avoidance must not require a walking solution
// to the ledge before either starting or releasing the local bypass.
hallway = false;
cornerMap = [RectArea(10, -600, 80, -72, 110), RectArea(11, 80, 740, -72, 110), RectArea(12, 740, 950, -72, 110)];
cornerMap[2].z = 96;
local ledgeGoal = Vector(880, 0, 96);
local climber = Human(ledgeGoal);
Left4Bots.Witches[1] <- Witch(large.pos);
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [climber];
assert(!planner.BuildRoute(entry, ledgeGoal, cornerMap[0], cornerMap[2]), "the full all-walking route fails at the later ledge");
local localGuide = planner.BuildFollowWalk(entry, ledgeGoal, cornerMap[0], cornerMap[2], [large]);
assert(localGuide && localGuide.partial && localGuide.route.top().x > large.radius && localGuide.route.top().x < 740,
	"the local guide stops on level ground past the Witch, before the ledge");
scope.Origin = entry;
scope.self.GetVelocity = @() travel;
scope.CurTime += 1;
Left4Bots.Settings.witch_avoidance_debug_duration = 0.6;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && debugLabels.top() == "WAIT: lane closed", "the debug hold explains that the narrow lane is closed");
Left4Bots.Settings.witch_avoidance_debug_duration = 0.0;
witchRage = 0.24;
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "detour" && !planner.Contains(scope.WitchVanilla.route.top(), large),
	"the waiting bot can cross when the lane opens without solving the distant ledge");
local ledgeDangers = planner.Observe(scope.self, entry, scope.CurTime, {}, null);
local localOrder = planner.Plan(entry, ledgeGoal, ledgeDangers, false, null, scope.self);
assert(localOrder.kind == "detour" && localOrder.tail.top().x < 740, "scripted bypass also hands off before the non-walking link");

scope.BotReset();
witchRage = 0.25;
climber.pos = left;
scope.Origin = past;
scope.self.GetVelocity = @() inward;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold", "bot on the far side was holding for a player across the Witch");
climber.pos = ledgeGoal;
scope.CurTime += 0.4;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && commands.top() == "reset",
	"release the old hold when the human is now reachable on a clear local corridor, despite the distant ledge");

// Open lane, but no body-clear bypass in the very narrow hall. Give native
// navigation a bounded chance without ever issuing a guessed position MOVE.
cornerMap = null;
hallway = true;
wallMin = -38;
wallMax = 38;
witchRage = 0.0;
Left4Bots.GetOtherAliveHumanSurvivors = @(userid) [beyondWitch];
scope.Origin = entry;
scope.self.GetVelocity = @() Vector(0, 0, 0);
scope.CurTime += 1;
Left4Bots.Settings.witch_avoidance_debug_duration = 0.6;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && debugLabels.top() == "WAIT: no checked bypass", "fixture has an open but unsolved lane");
scope.CurTime += planner.NoRouteWait + 0.1;
local beforeProbe = commands.len();
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "probe" && scope.self in walkButtons && commands.len() == beforeProbe + 1 &&
	commands.top() == "reset" && debugLabels.top() == "FOLLOW: native route check", "release the hold once and let native movement try at walk pace");
assert(planner.Observe(second, second.pos, scope.CurTime, {}, null)[0].closed, "the probe reserves the lane so no other bot can enter");
{
	local probeDangers = planner.Observe(scope.self, entry, scope.CurTime, {}, null);
	assert(!planner.ContinueFollowProbe(scope.self, entry, Vector(0, 0, 0), scope.WitchVanilla, probeDangers,
		scope.CurTime + planner.ProbeApproachTime + 0.1), "a native probe that never enters expires instead of keeping the lane");
}
Left4Bots.Settings.witch_avoidance_debug_duration = 0.0;
scope.Origin = Vector(-308, 0, 0);
scope.self.GetVelocity = @() travel;
witchRage = 0.25;
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "probe" && scope.WitchVanilla.probe.entered && commands.len() == beforeProbe + 1,
	"a bot already inside can keep walking when the lane closes to new entry");
scope.Origin = Vector(-95, 0, 0);
scope.CurTime += 0.2;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "detour" && scope.WitchVanilla.exitOnly && commands.top().x < scope.Origin.x,
	"abort the native probe and use a checked exit if movement is aimed too close to the Witch");

scope.BotReset();
witchRage = 0.0;
scope.MoveType = moveType.Order;
scope.CurrentOrder = { OrderType = "goto", DestPos = beyond, DestEnt = null };
scope.WitchMovePlan = null;
scope.Origin = entry;
scope.self.GetVelocity = @() Vector(0, 0, 0);
scope.CurTime += 1;
scope.BotMoveTo(beyond, true);
assert(scope.WitchMovePlan.kind == "hold", "scripted fixture starts without a checked route");
scope.CurTime += planner.NoRouteWait + 0.1;
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.kind == "probe" && !scope.MovePosReal && scope.MovePos == beyond && commands.top() == "reset",
	"scripted travel tries native movement without dropping the order or issuing an unchecked MOVE");
witchRage = 0.25;
scope.CurTime += 0.2;
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.kind == "hold" && scope.MovePosReal && !planner.GetPass(scope.self, 1),
	"close the probe before entry if rage reaches the cutoff");
scope.CurTime += planner.NoRouteWait + 0.2;
scope.BotMoveTo(beyond);
assert(scope.WitchMovePlan.kind == "hold", "a closed lane never falls back to native crossing");

Left4Bots.Settings.witch_avoidance_enabled = 0;
assert(!scope.BotUsesWitchAvoidance(), "disabled scripted travel keeps its normal Witch pause checks");
scope.BotMoveTo(beyond);
assert(!scope.WitchMovePlan && scope.MovePosReal == beyond && !(scope.self in walkButtons),
	"disabling an active hold restores the unchanged scripted destination and releases walk");

Left4Bots.Settings.witch_avoidance_enabled = 1;
scope.MoveType = moveType.None;
scope.CurTime += 1;
scope.BotThink_WitchVanilla();
assert(scope.WitchVanilla.kind == "hold" && scope.self in walkButtons, "enabling allows vanilla avoidance again");
Left4Bots.Settings.witch_avoidance_enabled = 0;
scope.BotThink_WitchVanilla();
assert(!scope.WitchVanilla.kind && !(scope.self in walkButtons) && commands.top() == "reset", "disabling releases the vanilla hold immediately");
{
	local beforeDisabled = commands.len();
	scope.CurTime += 1;
	scope.BotThink_WitchVanilla();
	assert(commands.len() == beforeDisabled && !scope.WitchVanilla.kind, "disabled vanilla avoidance stays inactive");
}
print("Witch avoidance tests passed\n");
