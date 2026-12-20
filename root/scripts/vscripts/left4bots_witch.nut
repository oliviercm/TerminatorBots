::Left4Bots.WitchAvoidance <- {
	HalfHeight = 72.0, // Compare foot positions; stacked floors should not block each other.
	HullPadding = 20.0,
	ProximityMargin = 96.0, // Still detect a nearby Witch if her pose or an intervening entity defeats the trace.
	WaypointRadius = 28.0,
	RecheckTime = 0.3,
	MemoryTime = 1.25,
	MotionLookahead = 0.6,
	MotionMaxLead = 64.0,
	MotionMinSpeed = 16.0,
	MotionRecheckDistance = 24.0,
	VanillaLookahead = 0.85,
	VanillaMinLookahead = 96.0,
	FollowMinSpeed = 24.0,
	FollowMinAlignment = 0.35,
	FollowMaxDistance = 1200.0,
	VanillaRecheckTime = 0.15,
	VanillaHoldRetry = 0.65,
	BypassArrival = 28.0,
	BypassMinLeg = 14.0,
	BypassBodyClearance = 48.0,
	BypassTraceMask = 33636363, // TRACE_MASK_PLAYER_SOLID, including player clip and solid props.
	WalkStep = 18.0, // Avoid deliberate jumps, climbs, and drops in a Witch detour.
	GroundStride = 40.0,
	HoldSnap = 8.0,
	HoldMargin = 20.0,
	WalkMargin = 64.0,
	FollowPrefixMin = 96.0,
	NoRouteWait = 2.0,
	ProbeApproachTime = 2.5,
	ProbeStallTime = 1.4,
	ProbeMaxTime = 10.0,
	PassTTL = 1.0,
	Passes = {}, // Witch id -> single crossing lease.
	WalkOwners = {}
};

::Left4Bots.WitchAvoidance.IsEnabled <- function ()
{
	local settings = ::Left4Bots.Settings;
	return settings.witch_avoidance_enabled == 1 && settings.witch_avoidance_radius > 0;
}

::Left4Bots.WitchAvoidance.Contains <- function (pos, danger)
{
	local d = pos - danger.pos;
	return d.z >= -HalfHeight && d.z <= HalfHeight && d.x * d.x + d.y * d.y <= danger.radius * danger.radius;
}

// Keep occupancy and pass ownership tied to Contains (the real cylinder).
// Movement checks also cover a conservative envelope of the next short wander step.
::Left4Bots.WitchAvoidance.Covers <- function (pos, danger)
{
	return Contains(pos, danger) || ("forecast" in danger && danger.forecast != null && Contains(pos, danger.forecast));
}

::Left4Bots.WitchAvoidance.Crosses <- function (from, to, danger, allowEscape = false)
{
	return CrossesCylinder(from, to, danger, allowEscape) ||
		("forecast" in danger && danger.forecast != null && CrossesCylinder(from, to, danger.forecast, allowEscape));
}

::Left4Bots.WitchAvoidance.CrossesCylinder <- function (from, to, danger, allowEscape)
{
	local a = from - danger.pos;
	local d = to - from;
	local lo = 0.0, hi = 1.0;
	// Clip the segment to the cylinder's height band before testing XY clearance.
	if (d.z > -0.001 && d.z < 0.001)
	{
		if (a.z < -HalfHeight || a.z > HalfHeight)
			return false;
	}
	else
	{
		local z1 = (-HalfHeight - a.z) / d.z;
		local z2 = ( HalfHeight - a.z) / d.z;
		lo = Left4Utils.Max(lo, Left4Utils.Min(z1, z2));
		hi = Left4Utils.Min(hi, Left4Utils.Max(z1, z2));
		if (lo > hi)
			return false;
	}

	local radial = a.x * d.x + a.y * d.y;
	local lenSq = d.x * d.x + d.y * d.y;
	if (allowEscape && Contains(from, danger) && radial >= 0 && (lenSq > 0.001 || !Contains(to, danger)))
		return false; // A bot caught inside may move monotonically outward, but not cross back in.

	local t = lenSq > 0.001 ? Left4Utils.Max(lo, Left4Utils.Min(hi, -radial / lenSq)) : lo;
	local x = a.x + d.x * t, y = a.y + d.y * t;
	return x * x + y * y <= danger.radius * danger.radius;
}

::Left4Bots.WitchAvoidance.RouteConflict <- function (route, dangers, allowEscape = false)
{
	for (local i = 1; i < route.len(); i++)
	{
		foreach (danger in dangers)
		{
			if (Crosses(route[i - 1], route[i], danger, allowEscape))
				return danger;
		}
	}
	return null;
}

::Left4Bots.WitchAvoidance.PointOnArea <- function (pos, area, inset = 0)
{
	local center = area.GetCenter();
	local halfX = Left4Utils.Max(0, area.GetSizeX() / 2.0 - inset);
	local halfY = Left4Utils.Max(0, area.GetSizeY() / 2.0 - inset);
	local point = Vector(Left4Utils.Max(center.x - halfX, Left4Utils.Min(pos.x, center.x + halfX)),
		Left4Utils.Max(center.y - halfY, Left4Utils.Min(pos.y, center.y + halfY)), center.z);
	return Vector(point.x, point.y, area.GetZ(point));
}

// Nav areas are rectangles. Prefer their shared opening to either area's center when
// building a corridor through a doorway or a turn.
::Left4Bots.WitchAvoidance.PortalPoints <- function (a, b)
{
	local ca = a.GetCenter(), cb = b.GetCenter();
	local loX = Left4Utils.Max(ca.x - a.GetSizeX() * 0.5, cb.x - b.GetSizeX() * 0.5);
	local hiX = Left4Utils.Min(ca.x + a.GetSizeX() * 0.5, cb.x + b.GetSizeX() * 0.5);
	local loY = Left4Utils.Max(ca.y - a.GetSizeY() * 0.5, cb.y - b.GetSizeY() * 0.5);
	local hiY = Left4Utils.Min(ca.y + a.GetSizeY() * 0.5, cb.y + b.GetSizeY() * 0.5);
	if (hiX - loX < -8 || hiY - loY < -8)
		return [];
	local center = Vector((loX + hiX) * 0.5, (loY + hiY) * 0.5, ca.z);
	local span = hiX - loX > hiY - loY ? Vector(Left4Utils.Max(0, (hiX - loX) * 0.5 - 16), 0, 0) :
		Vector(0, Left4Utils.Max(0, (hiY - loY) * 0.5 - 16), 0);
	local points = [];
	foreach (t in [0, -0.8, 0.8])
	{
		local point = center + span * t;
		local az = PointOnArea(point, a).z, bz = PointOnArea(point, b).z;
		if (abs(az - bz) <= WalkStep)
			points.append(Vector(point.x, point.y, (az + bz) * 0.5));
		if (span.Length() < 8)
			break;
	}
	return points;
}

::Left4Bots.WitchAvoidance.OnNavFloor <- function (point, area)
{
	if (!area || area.IsBlocked(TEAM_SURVIVORS, false))
		return false;
	local delta = point - PointOnArea(point, area);
	return abs(delta.z) <= WalkStep && delta.x * delta.x + delta.y * delta.y <= 32 * 32;
}

::Left4Bots.WitchAvoidance.BuildRoute <- function (from, to, startArea, endArea, maxLength = 0, portalSamples = null, walkingPrefix = null)
{
	if (!OnNavFloor(from, startArea) || !OnNavFloor(to, endArea))
		return null;
	if (startArea.GetID() == endArea.GetID())
		return [from, to];

	local reverseAreas = [];
	if (!Left4Utils.GetNavAreasFromBuildPath(startArea, endArea, to, maxLength, TEAM_SURVIVORS, false, reverseAreas))
		return null;

	if (reverseAreas.len() < 2 || reverseAreas.top().GetID() != startArea.GetID() || reverseAreas[0].GetID() != endArea.GetID())
		return null;
	local route = [from];
	for (local i = reverseAreas.len() - 1; i > 0; i--)
	{
		local next = reverseAreas[i - 1];
		local portal = PortalPoints(reverseAreas[i], next);
		// The engine can build paths through infected links or between stacked
		// areas. A missing walkable portal is not a leg to the next area center.
		if (!portal.len() || next.IsBlocked(TEAM_SURVIVORS, false))
		{
			if (walkingPrefix == null)
				return null;
			// For guidance only: end on this floor, not on the other side of
			// an unverified link. A forced walking leg may not take this shortcut.
			local edge = PointOnArea(next.GetCenter(), reverseAreas[i], 8);
			if ((edge - route.top()).Length() > 1)
				route.append(edge);
			walkingPrefix.truncated <- true;
			return route;
		}
		route.append(portal[0]);
		if (portalSamples != null)
			portalSamples.extend(portal);
	}
	route.append(to);
	return route;
}

// Vanilla may know how to finish a long route that isn't entirely walkable
// (stairs with a ledge, for example). For Witch guidance we only need a useful
// supported corridor well clear of the cylinder before that uncertain link.
::Left4Bots.WitchAvoidance.BuildFollowWalk <- function (from, to, start, end, dangers, portalSamples = null)
{
	if (!end || end.IsBlocked(TEAM_SURVIVORS, false))
		return null;
	local projected = !OnNavFloor(to, end);
	local goal = projected ? PointOnArea(to, end) : to;
	if (projected && (goal - to).Length() > 120)
		return null;
	local prefix = {};
	local route = BuildRoute(from, goal, start, end, 0, portalSamples, prefix);
	if (!route)
		return null;
	local partial = projected || "truncated" in prefix;
	if (partial)
	{
		if (RouteLength(route) < FollowPrefixMin)
			return null;
		foreach (danger in dangers)
		{
			local margin = PlannedBoundaryDistance(route.top(), danger);
			if (margin != null && margin < HoldMargin)
				return null;
		}
	}
	return { route = route, partial = partial };
}

::Left4Bots.WitchAvoidance.RouteLength <- function (route)
{
	local length = 0.0;
	for (local i = 1; i < route.len(); i++)
		length += (route[i] - route[i - 1]).Length();
	return length;
}

// Draw a horizontal ring at the effective radius (including hull clearance).
::Left4Bots.WitchAvoidance.DrawZone <- function (danger, duration, color = null)
{
	local center = danger.pos + Vector(0, 0, 5);
	if (!color)
		color = Vector(255, 80, 60);
	local segments = 32;
	local first = center + Vector(danger.radius, 0, 0);
	local last = first;
	for (local i = 1; i < segments; i++)
	{
		local angle = i * (6.28318530718 / segments);
		local point = center + Vector(cos(angle) * danger.radius, sin(angle) * danger.radius, 0);
		DebugDrawLine_vCol(last, point, color, true, duration);
		last = point;
	}
	DebugDrawLine_vCol(last, first, color, true, duration);
}

::Left4Bots.WitchAvoidance.DrawForcedMove <- function (origin, point, kind)
{
	local duration = ::Left4Bots.Settings.witch_avoidance_debug_duration;
	if (duration <= 0)
		return;

	local offset = Vector(0, 0, 8);
	local dest = point + offset;
	local color = kind == "hold" ? Vector(255, 210, 40) : Vector(40, 220, 255);
	DebugDrawLine_vCol(origin + offset, dest, color, true, duration);
	DebugDrawCircle(dest, color, 255, kind == "hold" ? 12 : 6, true, duration);
}

::Left4Bots.WitchAvoidance.DrawBypass <- function (plan)
{
	local duration = ::Left4Bots.Settings.witch_avoidance_debug_duration;
	if (duration <= 0 || !("blocker" in plan) || !plan.blocker)
		return;

	local body = { pos = plan.blocker.pos, radius = Left4Utils.Min(plan.blocker.radius, BypassBodyClearance) };
	DrawZone(body, duration, Vector(255, 160, 40));
	if (IsHolding(plan))
	{
		local reason = "WAIT: no checked bypass";
		if ("closed" in plan.blocker && plan.blocker.closed)
			reason = "WAIT: lane closed";
		else if (plan.kind == "detour")
			reason = "WAIT: blocked leg or rejoin";
		DebugDrawText(plan.point + Vector(0, 0, 20), reason, false, duration);
	}
	if (!("route" in plan) || !plan.route)
		return;
	local offset = Vector(0, 0, 8);
	for (local i = plan.next + 1; i < plan.route.len(); i++)
		DebugDrawLine_vCol(plan.route[i - 1] + offset, plan.route[i] + offset, Vector(80, 120, 255), true, duration);
	DebugDrawCircle(plan.route.top() + offset, Vector(90, 255, 120), 255, 10, true, duration);
	if ("tail" in plan && plan.tail)
	{
		for (local i = 1; i < plan.tail.len() && i <= 10; i++)
			DebugDrawLine_vCol(plan.tail[i - 1] + offset, plan.tail[i] + offset, Vector(70, 170, 105), true, duration);
	}
}

// Only release walk if Witch avoidance was the code that forced it.
::Left4Bots.WitchAvoidance.SetCrossingWalk <- function (bot, walk, now = 0.0)
{
	if (walk)
	{
		if (!(bot in WalkOwners) && Left4Utils.IsButtonForced(bot, BUTTON_WALK))
			return;
		if (!(bot in WalkOwners))
			Left4Utils.PlayerForceButton(bot, BUTTON_WALK);
		// A bot can be walking while it holds without owning a Witch pass.
		WalkOwners[bot] <- now + PassTTL;
	}
	else if (bot in WalkOwners)
	{
		if (bot.IsValid())
			Left4Utils.PlayerUnForceButton(bot, BUTTON_WALK);
		delete WalkOwners[bot];
	}
}

::Left4Bots.WitchAvoidance.ClearPasses <- function ()
{
	foreach (bot, owned in WalkOwners)
		if (bot.IsValid())
			Left4Utils.PlayerUnForceButton(bot, BUTTON_WALK);
	WalkOwners.clear();
	Passes.clear();
}

::Left4Bots.WitchAvoidance.GetRage <- function (witch)
{
	return Left4Utils.Max(NetProps.GetPropFloat(witch, "m_rage"), NetProps.GetPropFloat(witch, "m_wanderrage"));
}

::Left4Bots.WitchAvoidance.IsStartled <- function (witch)
{
	return witch && witch.IsValid() && (NetProps.GetPropInt(witch, "m_mobRush") != 0 || GetRage(witch) >= 1.0);
}

::Left4Bots.WitchAvoidance.PrunePasses <- function (now)
{
	foreach (id, pass in Passes)
	{
		local bot = pass.bot;
		if (!(id in ::Left4Bots.Witches) || ::Left4Bots.Witches[id] != pass.witch || IsStartled(pass.witch) ||
			now >= pass.until || !bot.IsValid() || bot.IsDead() || bot.IsDying())
			delete Passes[id];
	}
	foreach (bot, until in WalkOwners)
		if (now >= until || !bot.IsValid() || bot.IsDead() || bot.IsDying())
			SetCrossingWalk(bot, false);
}

::Left4Bots.WitchAvoidance.ReleasePass <- function (bot)
{
	SetCrossingWalk(bot, false);
	foreach (id, pass in Passes)
		if (pass.bot == bot)
			delete Passes[id];
}

::Left4Bots.WitchAvoidance.GetPass <- function (bot, id)
{
	return id in Passes && Passes[id].bot == bot ? Passes[id] : null;
}

::Left4Bots.WitchAvoidance.InsideByAnotherBot <- function (danger, bot)
{
	foreach (survivors in [::Left4Bots.Survivors, ::Left4Bots.L4D1Survivors])
		foreach (survivor in survivors)
			if (survivor != bot && survivor.IsValid() && !survivor.IsDead() && !survivor.IsDying() &&
				IsPlayerABot(survivor) && Contains(survivor.GetOrigin(), danger))
				return true;
	return false;
}

::Left4Bots.WitchAvoidance.HasInsidePass <- function (bot, origin, now)
{
	if (!IsEnabled())
		return false;
	foreach (id, pass in Passes)
	{
		if (pass.bot == bot && now < pass.until && id in ::Left4Bots.Witches && ::Left4Bots.Witches[id] == pass.witch &&
			pass.witch.IsValid() && !IsStartled(pass.witch) && NetProps.GetPropInt(pass.witch, "m_lifeState") == 0 && !NetProps.GetPropInt(pass.witch, "m_bIsBurning") &&
			Contains(origin, { pos = pass.witch.GetOrigin(), radius = pass.radius }))
			return true;
	}
	return false;
}

::Left4Bots.WitchAvoidance.BlockerIsStartled <- function (plan)
{
	return plan && "blocker" in plan && plan.blocker && "ent" in plan.blocker && IsStartled(plan.blocker.ent);
}

::Left4Bots.WitchAvoidance.IsHolding <- function (plan)
{
	return plan && (plan.kind == "hold" || ("blocked" in plan && plan.blocked));
}

::Left4Bots.WitchAvoidance.CurrentBlocker <- function (blocker, dangers)
{
	if (blocker)
		foreach (danger in dangers)
			if (danger == blocker || ("ent" in danger && "ent" in blocker && danger.ent == blocker.ent))
				return danger;
	return null;
}

::Left4Bots.WitchAvoidance.BoundaryDistance <- function (origin, danger)
{
	local delta = origin - danger.pos;
	return abs(delta.z) > HalfHeight ? null : sqrt(delta.x * delta.x + delta.y * delta.y) - danger.radius;
}

::Left4Bots.WitchAvoidance.PlannedBoundaryDistance <- function (origin, danger)
{
	local margin = BoundaryDistance(origin, danger);
	local forecast = "forecast" in danger && danger.forecast ? BoundaryDistance(origin, danger.forecast) : null;
	return margin == null ? forecast : (forecast == null ? margin : Left4Utils.Min(margin, forecast));
}

::Left4Bots.WitchAvoidance.WithRadius <- function (danger, radius)
{
	local cylinder = { pos = danger.pos, radius = radius };
	if ("forecast" in danger && danger.forecast)
		cylinder.forecast <- { pos = danger.forecast.pos, radius = radius + (danger.forecast.radius - danger.radius) };
	return cylinder;
}

::Left4Bots.WitchAvoidance.BlockerMoved <- function (blocker, pos)
{
	return (pos - blocker.pos).Length() >= MotionRecheckDistance;
}

::Left4Bots.WitchAvoidance.BlockerHasMotion <- function (previous, current)
{
	return previous && current && (("forecast" in previous && previous.forecast) ||
		("forecast" in current && current.forecast) || BlockerMoved(previous, current.pos));
}

// Prefer a little room outside the ring so vanilla's next step can't put the
// bot right back inside. Every candidate still needs a checked walking leg.
::Left4Bots.WitchAvoidance.HoldPoint <- function (bot, origin, dangers)
{
	local area = NavMesh.GetNearestNavArea(origin, 40, true, false);
	if (!OnNavFloor(origin, area) || InsideCylinder(origin, dangers))
		return null;
	local point = PointOnArea(origin, area);
	local distance = (origin - point).Length();
	local fallback = null;
	if (distance <= HoldSnap && !InsideCylinder(point, dangers, true) &&
		(distance < 1.0 ? HasGroundAlongLeg(bot, point, point, 0.0) : WalkableLeg(bot, origin, point, area, area, dangers)))
		fallback = point;
	local edge = null, clearance = HoldMargin;
	foreach (danger in dangers)
	{
		local margin = PlannedBoundaryDistance(origin, danger);
		if (margin != null && margin < clearance)
		{
			edge = danger;
			clearance = margin;
		}
	}
	if (!edge && fallback)
		return fallback;
	local radial = edge ? origin - ("forecast" in edge && edge.forecast ? edge.forecast.pos : edge.pos) : Vector(1, 0, 0);
	local angle = atan2(radial.y, radial.x);
	foreach (turn in [0, -1, 1, -2, 2, -3, 3, 4])
	{
		local a = angle + turn * 0.78539816339;
		local sample = origin + Vector(cos(a), sin(a), 0) * 36;
		local end = NavMesh.GetNearestNavArea(sample, HoldSnap, true, false);
		if (!end)
			continue;
		local anchor = PointOnArea(sample, end);
		local roomy = true;
		foreach (danger in dangers)
		{
			local margin = PlannedBoundaryDistance(anchor, danger);
			if (margin != null && margin < HoldMargin)
				roomy = false;
		}
		if (roomy && WalkableLeg(bot, origin, anchor, area, end, dangers))
			return anchor;
	}
	return fallback;
}

// A hold outside the cylinder shouldn't pin a bot in place while other infected attack.
// Check every nearby cylinder before yielding so a pass inside one isn't interrupted.
::Left4Bots.WitchAvoidance.ShouldYieldHold <- function (bot, origin, dangers)
{
	foreach (danger in dangers)
		if (Contains(origin, danger))
			return false;
	local l4b = ::Left4Bots;
	return l4b.HasVisibleSpecialInfectedWithin(bot, origin, 400) ||
		l4b.GetNearestVisibleTankWithin(bot, origin, 0, 800) || l4b.HasAngryCommonsWithin(origin, 3, 160, 100);
}

// If the local solver fails repeatedly, let native navigation try briefly,
// instead of retrying the exact same hold indefinitely. Only one calm lane
// is reserved, and neither entry to another cylinder nor body contact is OK.
::Left4Bots.WitchAvoidance.CheckProbe <- function (origin, velocity, blocker, dangers)
{
	if (!blocker || blocker.closed)
		return false;
	local speed = sqrt(velocity.x * velocity.x + velocity.y * velocity.y);
	local factor = speed > 1 ? Left4Utils.Min(0.55, 96.0 / speed) : 0.0;
	local ahead = origin + Vector(velocity.x, velocity.y, 0) * factor;
	foreach (danger in dangers)
	{
		local margin = PlannedBoundaryDistance(origin, danger);
		if (danger != blocker)
		{
			if ((margin != null && margin <= WalkMargin) || Crosses(origin, ahead, danger))
				return false;
		}
		else if (Crosses(origin, ahead, WithRadius(danger, Left4Utils.Min(danger.radius, BypassBodyClearance + 16))))
			return false;
	}
	return true;
}

::Left4Bots.WitchAvoidance.TryFollowProbe <- function (bot, origin, velocity, plan, previous, dangers, now)
{
	if (!plan || plan.kind != "hold" || !plan.blocker || !("id" in plan.blocker) || plan.blocker.closed)
		return plan;
	local sameHold = previous && previous.kind == "hold" && "noRouteSince" in previous && previous.noRouteSince != null &&
		CurrentBlocker(previous.blocker, dangers) == plan.blocker;
	plan.noRouteSince <- sameHold ? previous.noRouteSince : now;
	local margin = BoundaryDistance(origin, plan.blocker);
	if (now - plan.noRouteSince < NoRouteWait || margin == null || margin < 0 || margin > 160 ||
		ShouldYieldHold(bot, origin, dangers) || !CheckProbe(origin, velocity, plan.blocker, dangers))
		return plan;
	return { kind = "probe", blocker = plan.blocker, probe = { started = now, progressAt = now, last = origin, entered = false } };
}

::Left4Bots.WitchAvoidance.ContinueFollowProbe <- function (bot, origin, velocity, previous, dangers, now)
{
	local blocker = CurrentBlocker(previous.blocker, dangers);
	if (!blocker || !CheckProbe(origin, velocity, blocker, dangers))
		return null;
	local progress = previous.probe;
	if (now - progress.started >= ProbeMaxTime)
		return null;
	local inside = Contains(origin, blocker);
	if (!inside && (progress.entered || now - progress.started >= ProbeApproachTime || ShouldYieldHold(bot, origin, dangers)))
		return null;
	if ((origin - progress.last).Length() > 12)
	{
		progress.last = origin;
		progress.progressAt = now;
	}
	if (inside && now - progress.progressAt >= ProbeStallTime)
		return null;
	progress.entered = progress.entered || inside;
	return { kind = "probe", blocker = blocker, probe = progress };
}

::Left4Bots.WitchAvoidance.DrawFollowProbe <- function (origin)
{
	local duration = ::Left4Bots.Settings.witch_avoidance_debug_duration;
	if (duration > 0)
		DebugDrawText(origin + Vector(0, 0, 20), "FOLLOW: native route check", false, duration);
}

// Reserve the inside lane for one bot while its detour still uses it. Actual
// occupancy also blocks new entry, even if the occupant's lease was released.
::Left4Bots.WitchAvoidance.UpdatePass <- function (bot, origin, plan, dangers, now)
{
	local needed = {};
	if (plan)
	{
		foreach (danger in dangers)
			if ("committedInside" in danger && danger.committedInside)
				needed[danger.id] <- danger;
	}
	if (plan && plan.kind == "probe")
		needed[plan.blocker.id] <- plan.blocker;
	if (plan && plan.kind == "detour")
	{
		local route = [origin];
		if ("route" in plan && plan.route)
		{
			for (local i = plan.next; i < plan.route.len(); i++)
				route.append(plan.route[i]);
		}
		else
			route.append(plan.point);
		foreach (danger in dangers)
		{
			if (!("id" in danger) || ("closed" in danger && danger.closed))
				continue;
			// A forecast-only overlap does not reserve a pass.
			for (local i = 1; i < route.len(); i++)
				if (CrossesCylinder(route[i - 1], route[i], danger, false))
				{
					needed[danger.id] <- danger;
					break;
				}
		}
	}
	foreach (id, pass in Passes)
		if (pass.bot == bot && !(id in needed))
			delete Passes[id];
	foreach (id, danger in needed)
		if (!(id in Passes) || GetPass(bot, id))
			Passes[id] <- { witch = danger.ent, bot = bot, until = now + PassTTL, radius = danger.radius };
	ApplyWalkPace(bot, origin, plan, dangers, now);
}

::Left4Bots.WitchAvoidance.IsSitting <- function (danger)
{
	if (!danger || !("ent" in danger) || !danger.ent || !danger.ent.IsValid())
		return false;
	// A wandering Witch can stop to cry while standing. Use the model activity,
	// not movement or rage, to identify the seated idle and agitation poses.
	local witch = danger.ent;
	local activity = witch.GetSequenceActivityName(witch.GetSequence());
	return activity == "ACT_TERROR_WITCH_IDLE" || activity == "ACT_TERROR_WITCH_ANGRY" ||
		activity == "ACT_TERROR_WITCH_ANGRY_HIGH";
}

::Left4Bots.WitchAvoidance.ApplyWalkPace <- function (bot, origin, plan, dangers, now)
{
	if (::Left4Bots.Settings.witch_avoidance_walk == 0)
	{
		SetCrossingWalk(bot, false, now);
		return;
	}
	local holding = IsHolding(plan);
	local pacedBlocker = plan && (holding || plan.kind == "probe") && "blocker" in plan && IsSitting(plan.blocker);
	local nearEntry = pacedBlocker && !holding, targetedInside = false;
	local moving = plan && (plan.kind == "detour" || plan.kind == "escape") && !holding;
	foreach (danger in dangers)
	{
		if (!IsSitting(danger))
			continue;
		local margin = BoundaryDistance(origin, danger);
		// Keep walking near seated Witches even during a brief movement handoff.
		local plannedMargin = PlannedBoundaryDistance(origin, danger);
		nearEntry = nearEntry || (plannedMargin != null && plannedMargin <= WalkMargin) ||
			(moving && Crosses(origin, plan.point, danger));
		targetedInside = targetedInside || (margin != null && margin <= 0 &&
			NetProps.GetPropEntity(danger.ent, "m_clientLookatTarget") == bot);
	}
	SetCrossingWalk(bot, (holding && pacedBlocker) || (nearEntry && !targetedInside), now);
}

::Left4Bots.WitchAvoidance.Forecast <- function (sighting, radius)
{
	local lead = sighting.lead;
	// One circle encloses the current and projected rings and the sweep between them.
	return lead ? { pos = sighting.pos + lead * 0.5, radius = radius + lead.Length() * 0.5 } : null;
}

::Left4Bots.WitchAvoidance.Observe <- function (bot, origin, now, seen, ignored, tracked = null)
{
	if (!IsEnabled())
		return [];
	local l4b = ::Left4Bots;
	local radius = l4b.Settings.witch_avoidance_radius + HullPadding;
	local rageLimit = Left4Utils.Max(0.0, Left4Utils.Min(1.0, l4b.Settings.witch_avoidance_rage_limit));
	local range = Left4Utils.Max(500, radius + 300);
	local dangers = [];
	PrunePasses(now);
	foreach (id, sighting in seen)
	{
		if (!(id in l4b.Witches) || now >= sighting.until)
			delete seen[id];
	}

	foreach (id, witch in l4b.Witches)
	{
		if (witch == ignored || !witch.IsValid() || NetProps.GetPropInt(witch, "m_lifeState") != 0 || IsStartled(witch))
		{
			if (id in seen)
				delete seen[id];
			continue;
		}

		local pos = witch.GetOrigin();
		local delta = pos - origin;
		local nearRadius = radius + ProximityMargin;
		local nearby = delta.z >= -HalfHeight && delta.z <= HalfHeight && delta.x * delta.x + delta.y * delta.y <= nearRadius * nearRadius;
		// Near the avoidance zone, use proximity, not a trace that requires hitting the Witch's model.
		// Partial rage can close entry; a startled Witch never reaches this planner.
		if (nearby || (delta.Length() <= range && (witch == tracked || Left4Utils.CanTraceTo(bot, witch, l4b.Settings.tracemask_others))))
		{
			local last = id in seen && seen[id].ent == witch && seen[id].sampledAt != null ? seen[id] : null;
			// Sample displacement rather than relying on a velocity netprop for
			// animation-driven wandering. Never extrapolate from stale sightings.
			local sample = last ? last.sample : pos;
			local sampledAt = last ? last.sampledAt : now;
			local elapsed = now - sampledAt;
			local lead = last ? last.lead : null;
			if (elapsed >= 0.1)
			{
				local step = pos - sample;
				local distance = sqrt(step.x * step.x + step.y * step.y);
				local speed = distance / elapsed;
				lead = elapsed <= 0.8 && abs(step.z) <= WalkStep && speed >= MotionMinSpeed && speed <= 240.0 ?
					Vector(step.x, step.y, 0) * (Left4Utils.Min(MotionMaxLead, speed * MotionLookahead) / distance) : null;
				sample = pos;
				sampledAt = now;
			}
			seen[id] <- { ent = witch, pos = pos, until = now + MemoryTime, sample = sample, sampledAt = sampledAt, lead = lead };
		}
		else if (id in seen)
		{
			// Retain the last position, but stop forecasting through occlusion.
			seen[id].lead = null;
			seen[id].sampledAt = null;
		}
		if (id in seen && seen[id].ent == witch && (seen[id].pos - origin).Length() <= range)
		{
			local sighting = seen[id];
			local danger = { ent = witch, pos = sighting.pos, radius = radius, forecast = Forecast(sighting, radius) };
			danger.id <- id;
			// Close the lane early for either a sitting or a wandering Witch.
			danger.rage <- GetRage(witch);
			danger.angry <- danger.rage >= rageLimit;
			local pass = GetPass(bot, id);
			// An admitted bot already inside can finish even when the rage cutoff
			// closes entry. Otherwise, both reservations and occupants block entry.
			danger.committedInside <- pass && Contains(origin, danger);
			danger.closed <- !danger.committedInside && (danger.angry || (!pass && id in Passes) || InsideByAnotherBot(danger, bot));
			dangers.append(danger);
			local duration = l4b.Settings.witch_avoidance_debug_duration;
			if (duration > 0)
				DrawZone(danger, duration, danger.angry ? Vector(255, 40, 180) : (id in Passes || danger.closed ? Vector(255, 210, 40) : null));
		}
	}
	return dangers;
}

::Left4Bots.WitchAvoidance.Plan <- function (origin, goal, dangers, goalChanged = false, previous = null, bot = null, stalled = false)
{
	if (!dangers.len())
		return { kind = "direct", point = goal };
	if (InsideCylinder(origin, dangers))
	{
		local inside = PlanInside(bot, origin, dangers, previous, stalled);
		return inside ? inside : { kind = "yield", point = null };
	}
	// Keep a progressing bypass, but don't let a blocked leg take precedence over
	// a now-clear route from the bot's current position to the scripted goal.
	local next = null;
	if (!goalChanged && previous && "route" in previous && previous.route)
	{
		next = PlanVanilla(origin, previous.heading, dangers, previous, bot);
		local movingBlocker = "blocker" in previous && BlockerHasMotion(previous.blocker, CurrentBlocker(previous.blocker, dangers));
		if (next && next.kind == "detour" && !IsHolding(next) && !IsHolding(previous) && !stalled && !movingBlocker)
			return next;
	}

	local startArea = NavMesh.GetNearestNavArea(origin, 100, true, false);
	local goalArea = NavMesh.GetNearestNavArea(goal, 120, true, false);
	local walk = BuildFollowWalk(origin, goal, startArea, goalArea, dangers);
	local route = walk ? walk.route : null;
	local blocker = RouteConflict(route ? route : [origin, goal], dangers);
	if (!blocker || (!goalChanged && previous && "route" in previous && previous.route &&
		(origin - previous.route.top()).Length() <= BypassArrival && route && !RouteConflict(route, RejoinLimits(goal, dangers))))
		return { kind = "direct", point = goal };
	if (next && next.kind == "detour")
		return next;

	// Scripted travel uses the same clearance-first exit search as vanilla following.
	local heading = Vector(goal.x - origin.x, goal.y - origin.y, 0);
	if (heading.Length() > 1)
	{
		local direction = heading * (1.0 / heading.Length());
		local bypass = FindBypass(bot, origin, direction, dangers, BypassCores(dangers), blocker, goal);
		if (bypass)
			return { kind = "detour", point = bypass.route[0], heading = direction * 240, blocker = blocker, route = bypass.route,
				next = 0, bypassGoal = goal, tail = bypass.tail, blocked = false };
	}
	return { kind = "hold", point = origin, blocker = blocker };
}

// A cached outside hold can go stale between route checks as either actor moves.
::Left4Bots.WitchAvoidance.LocalLiveCylinders <- function (origin, ignored = null, seen = null)
{
	local radius = ::Left4Bots.Settings.witch_avoidance_radius + HullPadding;
	local dangers = [];
	foreach (id, witch in ::Left4Bots.Witches)
	{
		if (witch == ignored || !witch.IsValid() || NetProps.GetPropInt(witch, "m_lifeState") != 0)
			continue;
		local danger = { ent = witch, pos = witch.GetOrigin(), radius = radius };
		local margin = BoundaryDistance(origin, danger);
		if (margin != null && margin <= ProximityMargin && !IsStartled(witch))
		{
			if (seen && id in seen && seen[id].ent == witch && seen[id].lead)
				danger.forecast <- Forecast(seen[id], radius);
			dangers.append(danger);
		}
	}
	return dangers;
}

::Left4Bots.WitchAvoidance.InsideLiveCylinder <- function (origin, ignored = null)
{
	return InsideCylinder(origin, LocalLiveCylinders(origin, ignored)) != null;
}

::Left4Bots.WitchAvoidance.InsideCylinder <- function (origin, dangers, includeForecast = false)
{
	foreach (danger in dangers)
		if (includeForecast ? Covers(origin, danger) : Contains(origin, danger))
			return danger;
	return null;
}

// Inside a cylinder, never substitute a MOVE to the bot's feet. First finish the
// admitted route; if it cannot get out, look for a checked exit from this position.
::Left4Bots.WitchAvoidance.PlanInside <- function (bot, origin, dangers, previous, stalled = false)
{
	local blocker = InsideCylinder(origin, dangers);
	local cores = BypassCores(dangers);
	local start = NavMesh.GetNearestNavArea(origin, 100, true, false);
	local function CanStep(point)
	{
		return WalkableLeg(bot, origin, point, start, NavMesh.GetNearestNavArea(point, 48, true, false), cores);
	}
	local keep = null;
	if (previous && previous.kind == "detour" && "route" in previous && previous.route)
	{
		local route = previous.route, next = previous.next;
		if (next + 1 < route.len() && (origin - route[next]).Length() <= BypassArrival && CanStep(route[next + 1]))
			next++;
		local point = route[next];
		if ((point - origin).Length() > 4 && !RouteConflict([origin, point], cores, true) &&
			(!InsideCylinder(point, dangers, true) || next + 1 < route.len()))
		{
			keep = { kind = "detour", point = point, heading = previous.heading, blocker = blocker, route = route,
				next = next, bypassGoal = previous.bypassGoal, tail = previous.tail, blocked = false,
				exitOnly = "exitOnly" in previous && previous.exitOnly };
			if (!stalled)
				return keep;
		}
	}
	if (!start)
		return keep;

	local escape = null, best = null;
	local radial = Vector(origin.x - blocker.pos.x, origin.y - blocker.pos.y, 0);
	local angle = atan2(radial.y, radial.x);
	for (local i = 0; i < 16; i++)
	{
		local a = angle + i * (6.28318530718 / 16);
		local sample = Vector(blocker.pos.x, blocker.pos.y, origin.z) + Vector(cos(a), sin(a), 0) * (blocker.radius + 36);
		local end = NavMesh.GetNearestNavArea(sample, 72, true, false);
		if (!end || end.IsBlocked(TEAM_SURVIVORS, false))
			continue;
		local exit = PointOnArea(sample, end, 8);
		if (InsideCylinder(exit, dangers, true))
			continue;
		local route = BuildRoute(origin, exit, start, end);
		if (!route || RouteConflict(route, cores, true))
			continue;
		local length = RouteLength(route);
		if (best != null && length >= best)
			continue;
		// Pick the farthest reachable step on this corridor without cutting a wall.
		for (local j = route.len() - 1; j > 0; j--)
		{
			if ((route[j] - origin).Length() <= 4 || !CanStep(route[j]))
				continue;
			local remaining = route.slice(j);
			escape = { kind = "detour", point = route[j], heading = route[j] - origin, blocker = blocker,
				route = remaining, next = 0, bypassGoal = previous && "bypassGoal" in previous ? previous.bypassGoal : null,
				tail = [exit], blocked = false, exitOnly = true };
			best = length;
			break;
		}
	}
	return escape ? escape : keep;
}

::Left4Bots.WitchAvoidance.BypassCores <- function (dangers)
{
	local cores = [];
	foreach (danger in dangers)
		cores.append(WithRadius(danger, "closed" in danger && danger.closed ? danger.radius : Left4Utils.Min(danger.radius, BypassBodyClearance)));
	return cores;
}

// Nav overlap alone can hide a gap or a prop under the torso traces. Probe
// the floor along a forced walking leg without accepting a climb or a drop.
::Left4Bots.WitchAvoidance.HasGroundAlongLeg <- function (bot, from, to, length)
{
	local steps = Left4Utils.Max(1, ceil(length / GroundStride).tointeger());
	local offset = Vector(0, 0, WalkStep);
	for (local i = 0; i <= steps; i++)
	{
		local point = from + (to - from) * (i.tofloat() / steps);
		local trace = { start = point + offset, end = point - offset, ignore = bot, mask = BypassTraceMask };
		TraceLine(trace);
		if (!trace.hit || trace.fraction <= 0.01)
			return false;
	}
	return true;
}

// For a calm, unreserved Witch the hard boundary is only her immediate body clearance.
// An angry Witch or another bot's pass closes the full zone to entry.
::Left4Bots.WitchAvoidance.WalkableLeg <- function (bot, from, to, fromArea, toArea, cores, checked = null)
{
	if (!fromArea || !toArea || toArea.IsBlocked(TEAM_SURVIVORS, false) || RouteConflict([from, to], cores, true))
		return false;
	local d = to - from;
	local length = sqrt(d.x * d.x + d.y * d.y);
	if (length < 1.0 || abs(d.z) > 48)
		return false;
	local side = Vector(-d.y / length, d.x / length, 0);
	foreach (sample in [[0, 20], [0, 36], [-14, 36], [14, 36]])
	{
		local offset = Vector(0, 0, sample[1]) + side * sample[0];
		local trace = { start = from + offset, end = to + offset, ignore = bot, mask = BypassTraceMask };
		TraceLine(trace);
		if (trace.hit)
			return false;
	}
	local nav = BuildRoute(from, to, fromArea, toArea, (to - from).Length() * 1.5 + 32);
	if (!nav || RouteConflict(nav, cores, true) || RouteLength(nav) > (to - from).Length() * 1.5 + 32 ||
		!HasGroundAlongLeg(bot, from, to, length))
		return false;
	if (checked != null)
		checked.route <- nav;
	return true;
}

::Left4Bots.WitchAvoidance.DistanceToLeg <- function (from, to, danger)
{
	local a = from - danger.pos;
	local d = to - from;
	local lenSq = d.x * d.x + d.y * d.y;
	local t = lenSq > 0 ? Left4Utils.Max(0, Left4Utils.Min(1, -(a.x * d.x + a.y * d.y) / lenSq)) : 0;
	local x = a.x + d.x * t, y = a.y + d.y * t;
	return sqrt(x * x + y * y);
}

::Left4Bots.WitchAvoidance.LegClearance <- function (from, to, dangers, cap)
{
	foreach (danger in dangers)
		if (abs(danger.pos.z - from.z) <= HalfHeight || abs(danger.pos.z - to.z) <= HalfHeight)
		{
			cap = Left4Utils.Min(cap, DistanceToLeg(from, to, danger));
			if ("forecast" in danger && danger.forecast)
				cap = Left4Utils.Min(cap, DistanceToLeg(from, to, danger.forecast) - (danger.forecast.radius - danger.radius));
		}
	return cap;
}

::Left4Bots.WitchAvoidance.BypassExit <- function (point, direction, blocker)
{
	local relative = point - blocker.pos;
	return relative.x * direction.x + relative.y * direction.y >= Left4Utils.Max(52, blocker.radius * 0.65);
}

// Seed the exit search with the original nav corridor, including nearby doorways.
::Left4Bots.WitchAvoidance.RejoinCorridor <- function (guide, blocker, cores)
{
	local points = [guide[0]], distances = [0.0], transitions = [];
	local nearest = 0, nearestDistance = (guide[0] - blocker.pos).Length();
	for (local i = 1; i < guide.len(); i++)
	{
		local step = guide[i] - guide[i - 1];
		local length = step.Length();
		if (length < 1)
			continue;
		local count = ceil(length / 40.0).tointeger();
		for (local j = 1; j <= count; j++)
		{
			local point = guide[i - 1] + step * (j.tofloat() / count);
			distances.append(distances.top() + (point - points.top()).Length());
			points.append(point);
			local distance = (point - blocker.pos).Length();
			if (distance < nearestDistance)
			{
				nearest = points.len() - 1;
				nearestDistance = distance;
			}
		}
		if (i < guide.len() - 1)
			transitions.append(points.len() - 1);
	}
	if (points.len() < 2)
		return null;

	local reach = distances[nearest] + 96;
	// When a corner or doorway follows the Witch, finish that transition before
	// releasing the bot. Keep the extra commitment local to this pass.
	foreach (i in transitions)
		if (i >= nearest && distances[i] <= distances[nearest] + 300)
			reach = Left4Utils.Max(reach, distances[i] + 40);
	local index = nearest;
	while (index + 1 < points.len() && distances[index] < reach)
		index++;
	for (; index < points.len(); index++)
	{
		local tail = points.slice(index);
		local occupied = false;
		foreach (core in cores)
			if (Covers(tail[0], core))
				occupied = true;
		if (!occupied && !RouteConflict(tail, cores))
			return { points = points.slice(0, index + 1), tail = tail };
	}
	return null;
}

::Left4Bots.WitchAvoidance.RejoinLimits <- function (goal, dangers)
{
	// A continuation to a goal outside the cylinder must not send the bot back in.
	// If the player is inside a calm cylinder, keep the body-clearance rule instead.
	local limits = BypassCores(dangers);
	foreach (i, danger in dangers)
		if (!Contains(goal, danger))
			limits[i] = danger;
	return limits;
}

::Left4Bots.WitchAvoidance.FindBypass <- function (bot, origin, direction, dangers, cores, blocker, goal = null)
{
	local startArea = NavMesh.GetNearestNavArea(origin, 100, true, false);
	if (!startArea)
		return null;

	// Search both sides of the Witch, at several radii. Projection can turn an outer sample
	// into a wall-side waypoint on the usable edge of the nav mesh.
	local sectors = 16;
	local center = Vector(blocker.pos.x, blocker.pos.y, origin.z);
	local radial = origin - center;
	radial = radial.Length() > 1 ? radial * (1.0 / radial.Length()) : direction * -1;
	local side = Vector(-radial.y, radial.x, 0);
	// Avoid optimizing for an imaginary exit in the wrong direction. Use the actual follow
	// goal when known; otherwise use a local point ahead of the Witch on the incoming heading.
	if (!goal)
		goal = center + direction * (blocker.radius + 64);
	local goalArea = NavMesh.GetNearestNavArea(goal, 120, true, false);
	local portalSamples = [];
	if (!goalArea || goalArea.IsBlocked(TEAM_SURVIVORS, false))
		return null;
	local walk = BuildFollowWalk(origin, goal, startArea, goalArea, dangers, portalSamples);
	local guide = walk ? walk.route : null;
	local corridor = guide ? RejoinCorridor(guide, blocker, cores) : null;
	// A bad native shortcut is not proof that all local walking exits are bad.
	// Try the sampled floor around the Witch, but still require a valid tail.
	if (!corridor)
		corridor = { points = guide ? guide : [], tail = [goal] };
	local rejoin = corridor.tail[0];
	local onward = Vector(rejoin.x - center.x, rejoin.y - center.y, 0);
	local farSide = onward.Length() > 1 ? onward * (1.0 / onward.Length()) : direction;
	local preferred = blocker.radius;
	local radii = [BypassBodyClearance + 8, Left4Utils.Max(74, preferred * 0.45), Left4Utils.Max(96, preferred * 0.70),
		Left4Utils.Max(118, preferred * 0.88), preferred + 26, preferred + 118];
	local clearLimit = preferred + 1.0; // Don't score a tangential cylinder crossing as fully clear.
	local nodes = [{ point = origin, area = startArea, parent = -1, cost = 0.0, clearance = clearLimit, closed = false }];
	local tailLimits = RejoinLimits(goal, dangers);
	local function AddSample(point, area)
	{
		if (!area || area.IsBlocked(TEAM_SURVIVORS, false))
			return;
		foreach (core in cores)
			if (Covers(point, core))
				return;
		foreach (node in nodes)
			if ((point - node.point).Length() < 12)
				return;
		nodes.append({ point = point, area = area, parent = -1, cost = null, clearance = null, closed = false });
	}
	// Seed the graph with the walkable corridor itself, including narrow portal samples
	// which a ring around the Witch can easily miss. Bound optional samples beyond it.
	foreach (point in corridor.points)
		AddSample(point, NavMesh.GetNearestNavArea(point, 40, true, false));
	local localRange = Left4Utils.Max(400, preferred + 200);
	foreach (point in portalSamples)
		if ((point - origin).Length() <= localRange || (point - rejoin).Length() <= 120)
			AddSample(point, NavMesh.GetNearestNavArea(point, 40, true, false));
	local advanced = 0.0;
	foreach (i, point in corridor.tail)
	{
		if (i > 0)
			advanced += (point - corridor.tail[i - 1]).Length();
		if (advanced > preferred + 120)
			break;
		AddSample(point, NavMesh.GetNearestNavArea(point, 40, true, false));
	}
	for (local sector = 0; sector < sectors; sector++)
	{
		local a = sector * (6.28318530718 / sectors);
		local ray = radial * cos(a) + side * sin(a);
		foreach (radius in radii)
		{
			local sample = center + ray * radius;
			local area = NavMesh.GetNearestNavArea(sample, 72, true, false);
			if (!area || area.IsBlocked(TEAM_SURVIVORS, false))
				continue;
			local point = PointOnArea(sample, area, 16);
			if ((point - sample).Length() > 72 || abs(point.z - origin.z) > 48 || (point - origin).Length() <= BypassArrival)
				continue;
			AddSample(point, area);
		}
	}

	// Widest path: rank each route by its closest approach to a Witch. Cap that
	// score at the preferred radius, so equally clear routes don't take huge arcs.
	// The destination only checks the side and walkable continuation, not the score.
	for (local expanded = 0; expanded < nodes.len(); expanded++)
	{
		local best = -1;
		foreach (i, node in nodes)
		{
			if (node.closed || node.cost == null)
				continue;
			if (best < 0 || node.clearance > nodes[best].clearance ||
				(node.clearance == nodes[best].clearance && node.cost < nodes[best].cost))
				best = i;
		}
		if (best < 0)
			break;
		local curr = nodes[best];
		curr.closed = true;
		if (best > 0 && BypassExit(curr.point, farSide, blocker) && !InsideCylinder(curr.point, dangers, true))
		{
			local continuation = BuildFollowWalk(curr.point, goal, curr.area, goalArea, dangers);
			local tail = continuation ? continuation.route : null;
			if (tail && !RouteConflict(tail, continuation.partial ? dangers : tailLimits))
			{
				local route = [];
				for (local i = best; i > 0; i = nodes[i].parent)
					route.insert(0, nodes[i].point);
				return { route = route, tail = tail };
			}
		}

		foreach (i, node in nodes)
		{
			if (node.closed)
				continue;
			// The remaining walkable corridor, not the player bearing, determines progress.
			// A leg can move away from the player in XY to get through a corner doorway.
			local distance = (node.point - curr.point).Length();
			if (distance < BypassMinLeg || distance > Left4Utils.Min(300, blocker.radius + 140))
				continue;
			local clearance = LegClearance(curr.point, node.point, dangers, clearLimit);
			local bottleneck = Left4Utils.Min(curr.clearance, clearance);
			if (node.cost != null && (bottleneck < node.clearance || (bottleneck == node.clearance && curr.cost + distance >= node.cost)))
				continue;
			local checked = {};
			if (!WalkableLeg(bot, curr.point, node.point, curr.area, node.area, cores, checked))
				continue;
			// A portal can put the engine's nav route closer than the straight chord.
			for (local j = 1; j < checked.route.len(); j++)
				clearance = LegClearance(checked.route[j - 1], checked.route[j], dangers, clearance);
			bottleneck = Left4Utils.Min(curr.clearance, clearance);
			local cost = curr.cost + RouteLength(checked.route);
			if (node.cost == null || bottleneck > node.clearance || (bottleneck == node.clearance && cost < node.cost))
			{
				node.clearance = bottleneck;
				node.cost = cost;
				node.parent = best;
			}
		}
	}
	return null;
}

// Prefer the shortest nav route to a reachable human ahead. With one human, also consider their route
// while stopped or backing up, but only as a fallback when the Witch is between them and the bot.
::Left4Bots.WitchAvoidance.FollowIntent <- function (origin, velocity, humans)
{
	local heading = Vector(velocity.x, velocity.y, 0);
	local speed = heading.Length();
	if (speed >= FollowMinSpeed)
		heading = heading * (1.0 / speed);

	local startArea = null, sole = null, count = 0;
	local best = null, bestRouteLength = null;
	foreach (human in humans)
	{
		if (!human.IsValid() || human.IsDead() || human.IsDying())
			continue;
		count++;
		sole = human;
		if (speed < FollowMinSpeed)
			continue;
		local goal = human.GetOrigin();
		local delta = goal - origin;
		local distance = delta.Length();
		// Straight-line distance is only a range/alignment check and a lower bound on route length.
		if (distance < 1 || distance >= FollowMaxDistance || (bestRouteLength != null && distance >= bestRouteLength) ||
			delta.x * heading.x + delta.y * heading.y < distance * FollowMinAlignment)
			continue;
		if (!startArea)
			startArea = NavMesh.GetNearestNavArea(origin, 100, true, false);
		if (!startArea)
			return null;
		local endArea = NavMesh.GetNearestNavArea(goal, 120, true, false);
		local route = BuildRoute(origin, goal, startArea, endArea, FollowMaxDistance * 1.75);
		if (!route)
			continue;
		local length = RouteLength(route);
		if (bestRouteLength == null || length < bestRouteLength)
		{
			bestRouteLength = length;
			best = { target = human, route = route, weak = false };
		}
	}
	if (best || count != 1)
		return best;

	local goal = sole.GetOrigin();
	local distance = (goal - origin).Length();
	if (distance < 1 || distance >= FollowMaxDistance)
		return null;
	if (!startArea)
		startArea = NavMesh.GetNearestNavArea(origin, 100, true, false);
	local endArea = NavMesh.GetNearestNavArea(goal, 120, true, false);
	local route = BuildRoute(origin, goal, startArea, endArea, FollowMaxDistance * 1.75);
	return route ? { target = sole, route = route, weak = true } : null;
}

// Movement while holding belongs to our MOVE, so it can't tell us which human the bot
// wants to follow. Keep the previous human unless a nearer human has a clear
// route and the previous route would send the bot back into a cylinder.
::Left4Bots.WitchAvoidance.RecoverFollowIntent <- function (origin, humans, preferred, dangers = null)
{
	local start = NavMesh.GetNearestNavArea(origin, 100, true, false);
	if (!start)
		return null;
	local best = null, bestRouteLength = null, old = null, oldLength = null;
	local clear = null, clearLength = null;
	local fallback = null, fallbackLength = null;
	foreach (human in humans)
	{
		if (!human.IsValid() || human.IsDead() || human.IsDying())
			continue;
		local goal = human.GetOrigin();
		local distance = (goal - origin).Length();
		if (human != preferred && bestRouteLength != null && distance >= bestRouteLength &&
			(!dangers || (clearLength != null && distance >= clearLength)))
			continue;
		local end = NavMesh.GetNearestNavArea(goal, 120, true, false);
		local walk = dangers ? BuildFollowWalk(origin, goal, start, end, dangers) : null;
		local route = dangers ? (walk ? walk.route : null) : BuildRoute(origin, goal, start, end);
		if (!route)
			continue;
		local intent = { target = human, route = route, recovery = true, partial = walk && walk.partial };
		local length = RouteLength(route);
		local safe = dangers && !InsideCylinder(origin, dangers) && !RouteConflict(route, dangers);
		if (walk && walk.partial)
		{
			// Don't outrank a fully checked human route with a short prefix.
			local estimate = length + (goal - route.top()).Length();
			if (!fallback || human == preferred || (fallback.target != preferred && estimate < fallbackLength))
			{
				fallback = intent;
				fallbackLength = estimate;
			}
			continue;
		}
		if (human == preferred)
		{
			if (!dangers || safe)
				return intent;
			old = intent;
			oldLength = length;
		}
		if (bestRouteLength == null || length < bestRouteLength)
		{
			best = intent;
			bestRouteLength = length;
		}
		if (safe && (clearLength == null || length < clearLength))
		{
			clear = intent;
			clearLength = length;
		}
	}
	if (clear && clearLength < (old ? oldLength : bestRouteLength))
		return clear;
	return old ? old : (best ? best : fallback);
}

::Left4Bots.WitchAvoidance.FollowConflict <- function (route, dangers, lookDistance, requirePast = false)
{
	// Check only the upcoming route; don't take over now for a Witch much farther down the path.
	for (local i = 1; i < route.len() && lookDistance > 0; i++)
	{
		local from = route[i - 1];
		local step = route[i] - from;
		local length = step.Length();
		if (length < 1)
			continue;
		local to = from + step * Left4Utils.Min(1, lookDistance / length);
		lookDistance -= length;
		local danger = null;
		foreach (candidate in dangers)
		{
			local towardGoal = route.top() - candidate.pos;
			local towardStart = route[0] - candidate.pos;
			local goalDistance = sqrt(towardGoal.x * towardGoal.x + towardGoal.y * towardGoal.y);
			local side = goalDistance > 1 ? (towardStart.x * towardGoal.x + towardStart.y * towardGoal.y) / goalDistance : 0.0;
			if (requirePast && (side >= -BypassBodyClearance || goalDistance <= BypassBodyClearance))
				continue;
			// Once on the player's side, approaching them inside the soft zone should not
			// start another bypass unless the path would actually pass too close to the Witch.
			local closed = "closed" in candidate && candidate.closed;
			local test = !closed && side >= BypassBodyClearance ? WithRadius(candidate, Left4Utils.Min(candidate.radius, BypassBodyClearance)) : candidate;
			if (Crosses(from, to, test, true))
			{
				danger = candidate;
				break;
			}
		}
		if (!danger)
			continue;

		if (requirePast)
		{
			// With one human beyond the Witch, progress is toward them, even if the engine
			// was moving away or the first nav-area center sends the route sideways.
			local onward = route.top() - route[0];
			local forward = Vector(onward.x, onward.y, 0);
			if (forward.Length() > 1)
				return { danger = danger, direction = forward * (1.0 / forward.Length()) };
		}

		// Prefer the route's first point past the Witch, not the bot's current sidestep
		// or a straight line to the human that might point through a wall.
		local direction = Vector(step.x, step.y, 0);
		if (direction.Length() < 1)
			return { danger = danger, direction = null };
		direction = direction * (1.0 / direction.Length());
		for (local j = i; j < route.len(); j++)
		{
			if (!BypassExit(route[j], direction, danger))
				continue;
			local onward = Vector(route[j].x - danger.pos.x, route[j].y - danger.pos.y, 0);
			return { danger = danger, direction = onward * (1.0 / onward.Length()) };
		}
		return { danger = danger, direction = direction };
	}
	return null;
}

// A fresh route to a human on this side can prevent an unnecessary detour or
// let a finished leg hand off without first reaching the original exit.
::Left4Bots.WitchAvoidance.CanResumeFollow <- function (origin, intent, blocker, dangers)
{
	if (!intent || !blocker || InsideCylinder(origin, dangers))
		return false;
	local danger = CurrentBlocker(blocker, dangers);
	if (!danger)
		return false;
	local from = origin - danger.pos, to = intent.route.top() - danger.pos;
	return from.x * to.x + from.y * to.y > 0 && !RouteConflict(intent.route, dangers);
}

::Left4Bots.WitchAvoidance.DrawFollowTarget <- function (target)
{
	local duration = ::Left4Bots.Settings.witch_avoidance_debug_duration;
	if (duration > 0 && target && target.IsValid() && !target.IsDead() && !target.IsDying())
		DebugDrawCircle(target.GetOrigin() + Vector(0, 0, 8), Vector(230, 100, 255), 255, 15, true, duration);
}

::Left4Bots.WitchAvoidance.PlanVanilla <- function (origin, velocity, dangers, previous, bot = null, retry = true, intent = null, stalled = false)
{
	if (!dangers.len())
		return null;

	local inside = InsideCylinder(origin, dangers);
	if (inside && (("closed" in inside && inside.closed) || ("committedInside" in inside && inside.committedInside) ||
		(previous.kind == "detour" && "route" in previous && previous.route)))
		return PlanInside(bot, origin, dangers, previous, stalled);

	local exiting = !inside && previous.kind == "detour" && "exitOnly" in previous && previous.exitOnly;
	if (exiting && (stalled || (previous.next + 1 >= previous.route.len() && (origin - previous.point).Length() <= BypassArrival)))
	{
		local danger = CurrentBlocker(previous.blocker, dangers);
		if (intent && !RouteConflict(intent.route, dangers))
			return null;
		if (danger && "closed" in danger && danger.closed)
		{
			// The exit's tail only proves we got out. It doesn't prove vanilla's
			// real destination is reachable without turning around and re-entering.
			local goal = intent ? intent.route.top() : previous.bypassGoal;
			local toward = (goal ? goal : danger.pos) - origin;
			local heading = Vector(toward.x, toward.y, 0);
			if (heading.Length() > 1)
				heading = heading * (240.0 / heading.Length());
			return { kind = "hold", point = origin, heading = heading, blocker = danger, bypassGoal = goal };
		}
	}

	// Keep the incoming direction while our MOVE owns the bot; velocity then describes the detour.
	local heading = previous.kind ? previous.heading : Vector(velocity.x, velocity.y, 0);
	local speed = heading.Length();
	local direction = speed > 1 ? heading * (1.0 / speed) : Vector(0, 0, 0);
	local lookDistance = Left4Utils.Max(VanillaMinLookahead, speed * VanillaLookahead);
	local weak = intent && "weak" in intent && intent.weak;
	local recovering = previous.kind && intent && "recovery" in intent && intent.recovery;
	if (recovering)
	{
		foreach (danger in dangers)
			if ("committedInside" in danger && danger.committedInside)
				recovering = false; // Finish an admitted crossing even if the human changes sides.
	}
	local planned = (!previous.kind || recovering) && intent ?
		FollowConflict(intent.route, dangers, weak || recovering ? Left4Utils.Max(200, lookDistance) : lookDistance, weak) : null;
	local oldGoal = previous.kind && "bypassGoal" in previous ? previous.bypassGoal : null;
	local replaceBypass = false;
	if (recovering)
	{
		// A safe route to the player is an exit from the wait, regardless of the old heading.
		if (!planned)
			return null;
		// Don't tear down a temporarily blocked route just because of a small target movement.
		replaceBypass = previous.kind == "hold" || stalled || !oldGoal || (oldGoal - intent.route.top()).Length() > 64;
		if (replaceBypass && previous.kind != "hold")
			retry = true;
	}
	local cores = BypassCores(dangers);
	local goal = (!previous.kind || replaceBypass) && intent ? intent.route.top() : oldGoal;
	local blocker = null;
	if (planned && (!recovering || replaceBypass))
	{
		blocker = planned.danger;
		if (planned.direction)
		{
			direction = planned.direction;
			speed = Left4Utils.Max(speed, FollowMinSpeed);
			heading = direction * speed;
		}
	}
	else if (speed > 1)
	{
		// If the guessed route is clear, still react to an imminent crossing in actual motion.
		// Without a plausible follow target, retain the full velocity lookahead.
		local checkCore = !previous.kind && intent;
		local distance = checkCore ? Left4Utils.Min(RouteLength(intent.route), Left4Utils.Min(lookDistance, 64.0)) : lookDistance;
		local hit = RouteConflict([origin, origin + direction * distance], checkCore ? cores : dangers, true);
		if (hit && checkCore)
		{
			foreach (i, core in cores)
				if (core == hit)
					blocker = dangers[i];
		}
		else
			blocker = hit;
	}
	if (!blocker && speed <= 1)
	{
		for (local i = 0; i < cores.len(); i++)
			if (Covers(origin, cores[i]))
				blocker = dangers[i];
	}
	if (previous.kind && !replaceBypass && "blocker" in previous)
	{
		local tracked = CurrentBlocker(previous.blocker, dangers);
		if (tracked)
		{
			local bypass = previous.kind == "detour" && "route" in previous ? previous.route : null;
			if (bypass)
			{
				local next = previous.next;
				if (next < bypass.len() && (origin - bypass[next]).Length() <= BypassArrival)
					next++;
				local tail = "tail" in previous ? previous.tail : null;
				local tailBlocked = false;
				if (next >= bypass.len())
				{
					// Arriving within the tolerance doesn't count if the bot is still on the
					// wrong side of a wall. Verify the rejoin and the nav corridor beyond it.
					local exit = bypass.top();
					if ((origin - exit).Length() > 4 && !WalkableLeg(bot, origin, exit,
						NavMesh.GetNearestNavArea(origin, 100, true, false), NavMesh.GetNearestNavArea(exit, 40, true, false), cores))
						next = previous.next;
					else if (!tail || !RouteConflict(tail, RejoinLimits(tail.top(), dangers)))
						return null;
					else
					{
						next = previous.next;
						tailBlocked = true;
					}
				}
				if (!stalled)
				{
					// The graph already validated this leg. Don't rebuild it every think when
					// the Witch shifts or another survivor briefly obstructs a trace.
					local safe = !tailBlocked && !RouteConflict([origin, bypass[next]], cores, true);
					if (safe && (next != previous.next || IsHolding(previous)))
					{
						// Validate a waypoint shortcut before rounding a wall-side corner early.
						local area = NavMesh.GetNearestNavArea(origin, 100, true, false);
						safe = WalkableLeg(bot, origin, bypass[next], area, NavMesh.GetNearestNavArea(bypass[next], 40, true, false), cores);
					}
					if (!safe && !IsHolding(previous) && next != previous.next && (origin - bypass[previous.next]).Length() > 4 &&
						!RouteConflict([origin, bypass[previous.next]], cores, true))
					{
						next = previous.next;
						safe = true;
					}
					if (safe || !retry)
						return { kind = "detour", point = safe ? bypass[next] : origin, heading = heading, blocker = tracked,
							route = bypass, next = safe ? next : previous.next, bypassGoal = goal, tail = tail, blocked = !safe,
							exitOnly = exiting };
				}
				blocker = tracked;
			}
			else if (!blocker)
			{
				// Holding should not restore the same unsafe approach just because the bot came to a stop.
				blocker = RouteConflict([origin, origin + direction * (tracked.radius * 2 + 160)], [tracked]);
			}
		}
	}
	if (!blocker)
		return null;

	// Vanilla can briefly move toward the Witch while turning or resuming follow.
	// Don't turn that velocity sample into a new waypoint if the current nav route
	// to the human is clear and the bot is already on their side.
	if (!previous.kind && CanResumeFollow(origin, intent, blocker, dangers))
		return null;

	if (speed > 1 && retry)
	{
		local bypass = FindBypass(bot, origin, direction, dangers, cores, blocker, goal);
		if (bypass)
			return { kind = "detour", point = bypass.route[0], heading = heading, blocker = blocker, route = bypass.route,
				next = 0, bypassGoal = goal, tail = bypass.tail, blocked = false };
	}

	// Only back out of immediate contact when there is no pass; don't retreat just for entering the soft zone.
	local closed = "closed" in blocker && blocker.closed;
	local body = WithRadius(blocker, closed ? blocker.radius : Left4Utils.Min(blocker.radius, BypassBodyClearance));
	if (retry && Covers(origin, body))
	{
		local zone = "forecast" in body ? body.forecast : body;
		local away = Vector(origin.x - zone.pos.x, origin.y - zone.pos.y, 0);
		away = away.Length() > 1 ? away * (1.0 / away.Length()) : (speed > 1 ? direction * -1 : Vector(1, 0, 0));
		local sample = Vector(zone.pos.x, zone.pos.y, origin.z) + away * (zone.radius + 32);
		local area = NavMesh.GetNearestNavArea(sample, 72, true, false);
		if (area && !area.IsBlocked(TEAM_SURVIVORS, false))
		{
			local point = PointOnArea(sample, area);
			if (!Covers(point, body) && WalkableLeg(bot, origin, point, NavMesh.GetNearestNavArea(origin, 100, true, false), area, cores))
				return { kind = "escape", point = point, heading = heading, blocker = blocker };
		}
	}
	if (inside)
		return PlanInside(bot, origin, dangers, previous, stalled);
	return { kind = "hold", point = origin, heading = heading, blocker = blocker, bypassGoal = goal };
}
