//--------------------------------------------------------------------------------------------------
//     GitHub:		https://github.com/smilz0/Left4Bots
//     Workshop:	https://steamcommunity.com/sharedfiles/filedetails/?id=3022416274
//--------------------------------------------------------------------------------------------------

Msg("Including left4bots_ai...\n");

// AI Move types from the lowest to the highest priority one
// HighPriority is used in spit/charger dodging and other high priority MOVEs
enum AI_MOVE_TYPE {
	None,
	Pickup,
	Order,
	PickupHigh,
	Defib,
	Door, // This is used for saferoom doors only (other doors are handled as orders and so with Order priority)
	HighPriority
}

// AI Throw types
enum AI_THROW_TYPE {
	None,
	Tank,  // Throwing molotov/bile at a tank (ThrowTarget is the tank)
	Horde, // Throwing pipe/bile at hordes (ThrowTarget is our target position)
	Manual // Throwing anything at a given position
}

// AI Door actions
enum AI_DOOR_ACTION {
	None,
	Open,		// Open the door
	Close,		// Close the door
	Saferoom	// Check if we're fully in the saferoom, then Close
}

//lxc According to the level of threat
enum AI_AIM_TYPE {
	None,
	Low,
	Shoot, //rescue friend, "destroy" order...
	Melee, //melee
	Shove, //shove
	Order, //normal order
	Throw, //grenade
	Rock,  //we can dodge it, so put it in front of the witch
	Witch
}

// Add the main AI think function to the given bot and initialize it
::Left4Bots.AddBotThink <- function (bot)
{
	Logger.Debug("AddBotThink -> " + bot.GetPlayerName());

	AddThinkToEnt(bot, null);

	bot.ValidateScriptScope();
	local scope = bot.GetScriptScope();

	scope.L4B <- ::Left4Bots; // TODO: also Settings and Left4Utils?
	scope.CharId <- NetProps.GetPropInt(bot, "m_survivorCharacter");
	//scope.FuncI <- 0; //scope.CharId % 5; // <- this makes the bots start the sub-think functions in different order so they don't "Use" pickups or do things at the exact same time
	scope.FuncI <- (scope.CharId - 1) % 5; // <- this makes the bots start the sub-think functions in different order so they don't "Use" pickups or do things at the exact same time
	// CharIds are supposed to be from 1 to 8 so FuncI shouldn't be <0. But you never know...
	if (scope.FuncI < 0)
		scope.FuncI = 0; // Btw, we start from 0 now because the FuncI++ has been moved to the beginning of the think function
	scope.UserId <- bot.GetPlayerUserId();
	scope.Origin <- bot.GetOrigin(); // This will be updated each tick by the BotThink_Main think function. It is meant to replace all the self.GetOrigin() used by the various funcs
	scope.CurTime <- Time(); // Same ^
	scope.ActiveWeapon <- null; // ^
	scope.ActiveWeaponId <- null; // ^
	scope.ActiveWeaponSlot <- null; // ^
	scope.MoveEnt <- null;
	scope.MovePos <- null;
	scope.MovePosReal <- null;
	scope.MoveType <- AI_MOVE_TYPE.None;
	scope.MoveTime <- 0;
	scope.MoveTimeout <- 0;
	scope.NeedMove <- 0;
	scope.CanReset <- true;
	scope.DelayedReset <- false;
	scope.Paused <- 0; // Paused = 0 = not in pause. Paused > 0 (Time() of when the pause started) = in pause
	scope.WeaponsToSearch <- {};
	scope.UpgradesToSearch <- {};
	scope.TimePickup <- 0;
	scope.LastPickup <- 0;
	scope.DroppedPrimaries <- {}; // Entity indexes -> Time() of the primary weapons we left on the ground by picking up another primary
	scope.CurrentOrder <- null;
	scope.Orders <- [];
	scope.WitchSightings <- {};
	scope.WitchMovePlan <- null;
	scope.WitchVanilla <- { kind = null, point = null, heading = null, nextCheck = 0.0, nextMove = 0.0 };
	scope.ThrowType <- AI_THROW_TYPE.None;
	scope.ThrowTarget <- null;
	scope.ThrowStartedOn <- 0;
	scope.PickupMoveEnt <- null; // The item we are currently trying to pick up
	scope.PickupMoveTime <- 0; // Time() of when we started trying to pick up PickupMoveEnt (the attempt is tracked per item)
	scope.PickupSkip <- {}; // Entity indexes -> Time() until when an item must be ignored as a pick-up (we gave up on it)
	scope.PickupMoveDist <- -1; // Distance from the item we are moving for, at the last pick-up MOVE progress check (-1 = no check yet)
	scope.PickupMoveDistTime <- 0; // Time() of that last pick-up MOVE progress check
	scope.DoorEnt <- null; // Used for AI_MOVE_TYPE.Door
	scope.DoorZ <- 0; // Used for AI_MOVE_TYPE.Door
	scope.DoorAct <- AI_DOOR_ACTION.None; // Used for AI_MOVE_TYPE.Door
	scope.Waiting <- false;
	scope.SM_IsStuck <- false;
	scope.SM_StuckPos <- Vector(0, 0, 0);
	scope.SM_StuckTime <- 0;
	scope.SM_MoveTime <- 0;
	scope.CarryItem <- null;
	scope.CarryItemWeaponId <- 0;
	scope.HurryUntil <- 0;
	scope.UseWeapons <- {};
	scope.ForcePickup <- null;

	LoadWeaponPreferences(bot, scope);

	scope["BotThink_Main"] <- AIFuncs.BotThink_Main;
	scope["BotThink_Pickup"] <- AIFuncs.BotThink_Pickup;
	scope["BotThink_Defib"] <- AIFuncs.BotThink_Defib;
	scope["BotThink_Throw"] <- AIFuncs.BotThink_Throw;
	scope["BotThink_Orders"] <- AIFuncs.BotThink_Orders;
	scope["BotUsesWitchAvoidance"] <- AIFuncs.BotUsesWitchAvoidance;
	scope["BotPlanWitchMove"] <- AIFuncs.BotPlanWitchMove;
	scope["BotThink_WitchVanilla"] <- AIFuncs.BotThink_WitchVanilla;
	scope["BotThink_Door"] <- AIFuncs.BotThink_Door;
	scope["BotThink_Misc"] <- AIFuncs.BotThink_Misc;
	scope["BotManualAttack"] <- AIFuncs.BotManualAttack;
	scope["BotStuckMonitor"] <- AIFuncs.BotStuckMonitor;
	scope["BotMoveTo"] <- AIFuncs.BotMoveTo;
	scope["BotMoveToNav"] <- AIFuncs.BotMoveToNav;
	scope["BotMoveReset"] <- AIFuncs.BotMoveReset;
	scope["BotReset"] <- AIFuncs.BotReset;
	scope["BotUpdatePickupToSearch"] <- AIFuncs.BotUpdatePickupToSearch;
	scope["BotGetNearestPickupWithin"] <- AIFuncs.BotGetNearestPickupWithin;
	scope["BotPickupMoveTo"] <- AIFuncs.BotPickupMoveTo;
	scope["BotSkipPickup"] <- AIFuncs.BotSkipPickup;
	scope["BotInitializeCurrentOrder"] <- AIFuncs.BotInitializeCurrentOrder;
	scope["BotFinalizeCurrentOrder"] <- AIFuncs.BotFinalizeCurrentOrder;
	scope["BotGetOrders"] <- AIFuncs.BotGetOrders;
	scope["BotCancelCurrentOrder"] <- AIFuncs.BotCancelCurrentOrder;
	scope["BotCancelOrder"] <- AIFuncs.BotCancelOrder;
	scope["BotCancelOrders"] <- AIFuncs.BotCancelOrders;
	scope["BotCancelAutoOrders"] <- AIFuncs.BotCancelAutoOrders;
	scope["BotCancelOrdersDestEnt"] <- AIFuncs.BotCancelOrdersDestEnt;
	scope["BotCancelDefib"] <- AIFuncs.BotCancelDefib;
	scope["BotCancelAll"] <- AIFuncs.BotCancelAll;
	scope["BotIsInPause"] <- AIFuncs.BotIsInPause;
	scope["BotPause"] <- AIFuncs.BotPause;
	scope["BotUnPause"] <- AIFuncs.BotUnPause;
	scope["BotOnPause"] <- AIFuncs.BotOnPause;
	scope["BotOnResume"] <- AIFuncs.BotOnResume;

	//lxc add
	scope.AimType <- AI_AIM_TYPE.None;
	scope.AimHead <- true;
	scope.AimEnt <- null; //if target is moving, we can follow it current pos each time
	scope.AimPos <- null; //for fixed pos
	//↑ only set one of this.
	scope.AimPitch <- 0;
	scope.AimYaw <- 0;
	scope.LastAimTime <- 0;
	scope.LastAimAngles <- null;
	scope.Aim_StartTime <- 0;
	scope.Aim_Duration <- 0;
	scope.Aim_TimeStamp <- 0; //if not update target until this time, close func
	scope["BotAim"] <- AIFuncs.BotAim;
	scope["BotSetAim"] <- AIFuncs.BotSetAim;
	scope["BotUnSetAim"] <- AIFuncs.BotUnSetAim;
	scope["BotLookAt"] <- AIFuncs.BotLookAt;
	//lxc don't send move command until
	scope.NextMoveTime <- 0;
	//lxc lock func
	scope.OrderHuman <- null;
	scope.OrderTarget <- null;
	scope["BotLockShoot"] <- AIFuncs.LockShoot;

	//lxc add
	scope.Airborne <- false;
	scope.AttackButtonForced <- false;

	AddThinkToEnt(bot, "BotThink_Main");
}

// Add the main AI think function to the given extra L4D1 bot and initialize it
::Left4Bots.AddL4D1BotThink <- function (bot)
{
	Logger.Debug("AddL4D1BotThink -> " + bot.GetPlayerName());

	AddThinkToEnt(bot, null);

	bot.ValidateScriptScope();
	local scope = bot.GetScriptScope();

	scope.L4B <- ::Left4Bots; // TODO: also Settings and Left4Utils?
	scope.CharId <- NetProps.GetPropInt(bot, "m_survivorCharacter");
	scope.FuncI <- (scope.CharId - 1) % 5; // <- this makes the bots start the sub-think functions in different order so they don't "Use" pickups or do things at the exact same time
	// CharIds are supposed to be from 1 to 8 so FuncI shouldn't be <0. But you never know...
	if (scope.FuncI < 0)
		scope.FuncI = 0; // Btw, we start from 0 now because the FuncI++ has been moved to the beginning of the think function
	scope.UserId <- bot.GetPlayerUserId();
	scope.Origin <- bot.GetOrigin(); // This will be updated each tick by the BotThink_Main think function. It is meant to replace all the self.GetOrigin() used by the various funcs
	scope.CurTime <- Time(); // Same ^
	scope.ActiveWeapon <- null; // ^
	scope.ActiveWeaponId <- null; // ^
	scope.ActiveWeaponSlot <- null; // ^
	scope.MoveEnt <- null;
	scope.MovePos <- null;
	scope.MovePosReal <- null;
	scope.MoveType <- AI_MOVE_TYPE.None;
	scope.MoveTime <- 0;
	scope.MoveTimeout <- 0;
	scope.NeedMove <- 0;
	scope.CanReset <- true;
	scope.DelayedReset <- false;
	scope.Paused <- 0; // Paused = 0 = not in pause. Paused > 0 (Time() of when the pause started) = in pause
	scope.WeaponsToSearch <- {};
	scope.UpgradesToSearch <- {};
	scope.TimePickup <- 0;
	scope.LastPickup <- 0;
	scope.DroppedPrimaries <- {}; // Entity indexes -> Time() of the primary weapons we left on the ground by picking up another primary
	scope.ThrowType <- AI_THROW_TYPE.None;
	scope.ThrowTarget <- null;
	scope.ThrowStartedOn <- 0;
	scope.PickupMoveEnt <- null; // The item we are currently trying to pick up
	scope.PickupMoveTime <- 0; // Time() of when we started trying to pick up PickupMoveEnt (the attempt is tracked per item)
	scope.PickupSkip <- {}; // Entity indexes -> Time() until when an item must be ignored as a pick-up (we gave up on it)
	scope.PickupMoveDist <- -1; // Distance from the item we are moving for, at the last pick-up MOVE progress check (-1 = no check yet)
	scope.PickupMoveDistTime <- 0; // Time() of that last pick-up MOVE progress check
	scope.Waiting <- false;
	scope.HurryUntil <- 0;
	scope.UseWeapons <- {};

	LoadWeaponPreferences(bot, scope);

	scope.WitchSightings <- {};
	scope.WitchVanilla <- { kind = null, point = null, heading = null, nextCheck = 0.0, nextMove = 0.0 };
	scope["BotThink_Main"] <- AIFuncs.BotThink_Main_L4D1;
	scope["BotThink_WitchVanilla"] <- AIFuncs.BotThink_WitchVanilla;
	scope["BotThink_Pickup"] <- AIFuncs.BotThink_Pickup;
	scope["BotThink_Throw"] <- AIFuncs.BotThink_Throw;
	scope["BotManualAttack"] <- AIFuncs.BotManualAttack;
	scope["BotMoveTo"] <- AIFuncs.BotMoveTo;
	scope["BotMoveToNav"] <- AIFuncs.BotMoveToNav;
	scope["BotMoveReset"] <- AIFuncs.BotMoveReset;
	scope["BotReset"] <- AIFuncs.BotReset;
	scope["BotUpdatePickupToSearch"] <- AIFuncs.BotUpdatePickupToSearch;
	scope["BotGetNearestPickupWithin"] <- AIFuncs.BotGetNearestPickupWithin;
	scope["BotPickupMoveTo"] <- AIFuncs.BotPickupMoveTo;
	scope["BotSkipPickup"] <- AIFuncs.BotSkipPickup;

	//lxc add
	scope.AimType <- AI_AIM_TYPE.None;
	scope.AimHead <- true;
	scope.AimEnt <- null; //if target is moving, we can follow it current pos each time
	scope.AimPos <- null; //for fixed pos
	//↑ only set one of this.
	scope.AimPitch <- 0;
	scope.AimYaw <- 0;
	scope.LastAimTime <- 0;
	scope.LastAimAngles <- null;
	scope.Aim_StartTime <- 0;
	scope.Aim_Duration <- 0;
	scope.Aim_TimeStamp <- 0; //if not update target until this time, close func
	scope["BotAim"] <- AIFuncs.BotAim;
	scope["BotSetAim"] <- AIFuncs.BotSetAim;
	scope["BotUnSetAim"] <- AIFuncs.BotUnSetAim;
	scope["BotLookAt"] <- AIFuncs.BotLookAt;
	//lxc don't send move command until
	scope.NextMoveTime <- 0;

	//lxc add
	scope.Airborne <- false;
	scope.AttackButtonForced <- false;

	AddThinkToEnt(bot, "BotThink_Main");
}

::Left4Bots.RemoveBotThink <- function (bot)
{
	WitchAvoidance.ReleasePass(bot);
	AddThinkToEnt(bot, null);
}

::Left4Bots.ClearBotThink <- function ()
{
	foreach (id, bot in Bots)
	{
		if (bot.IsValid())
			AddThinkToEnt(bot, null);
	}
}

// Returns the table representing the order with the given parameters, or null if the given bot is invalid or orderType is unknown
::Left4Bots.BotOrderPrepare <- function (bot, orderType, from = null, destEnt = null, destPos = null, destLookAtPos = null, holdTime = 0.0, canPause = true, param1 = null)
{
	if (!IsHandledBot(bot))
		return null;

	if (!(orderType in OrderPriorities))
		return null;

	local order = { OrderType = orderType, Priority = OrderPriorities[orderType], From = from, DestEnt = destEnt, DestPos = destPos, DestLookAtPos = destLookAtPos, HoldTime = holdTime, CanPause = canPause, Param1 = param1 };
	switch (orderType)
	{
		case "lead":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerLeadStart, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius_lead;
			order.MaxSeparation <- Settings.lead_max_separation;
			break;
		}
		case "witch":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius_witch;
			order.MaxSeparation <- 0;
			break;
		}
		case "heal":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius_heal;
			order.MaxSeparation <- 0;
			break;
		}
		case "tempheal":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius;
			order.MaxSeparation <- 0;
			break;
		}
		case "use":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			local entClass = destEnt.GetClassname();
			if (entClass.find("weapon_") != null || entClass.find("prop_physics") != null)
				order.DestRadius <- Settings.pickups_pick_range;
			//else if (entClass.find("func_button") != null || entClass.find("trigger_finale") != null || entClass.find("prop_door_rotating") != null)
			//	order.DestRadius <- 50;
			else// if (entClass == "prop_minigun")
				order.DestRadius <- Settings.move_end_radius;

			order.MaxSeparation <- 0;
			break;
		}
		case "scavenge":
		{
			local wId = Left4Utils.GetWeaponId(destEnt);
			if (Left4Utils.GetWeaponSlotById(wId) != 5)
				return null; // Not a carriable item

			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.Param1 <- wId;
			order.DestRadius <- Settings.move_end_radius_scavenge;
			order.MaxSeparation <- 0;
			break;
		}
		case "carry":
		{
			local wId = Left4Utils.GetWeaponId(destEnt);
			if (Left4Utils.GetWeaponSlotById(wId) != 5)
				return null; // Not a carriable item

			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.Param1 <- wId;
			order.DestRadius <- Settings.pickups_pick_range;
			order.MaxSeparation <- 0;
			break;
		}
		case "deploy":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.pickups_pick_range;
			order.MaxSeparation <- 0;
			break;
		}
		case "follow":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius_follow;
			order.MaxSeparation <- 0;
			break;
		}
		case "wait":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius_wait;
			order.MaxSeparation <- 0;
			break;
		}
		case "destroy":
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius;
			order.MaxSeparation <- 0;
			break;
		}
		default:
		{
			if (from)
				SpeakRandomVocalize(bot, VocalizerYes, RandomFloat(0.2, 0.5));

			order.DestRadius <- Settings.move_end_radius;
			order.MaxSeparation <- 0;
		}
	}
	return order;
}

// Append an order to the given bot's queue. No check on priorities
// Returns the order's position in the bot's queue (where 1 = first position), or -1 if bad bot/orderType
::Left4Bots.BotOrderAppend <- function (bot, orderType, from = null, destEnt = null, destPos = null, destLookAtPos = null, holdTime = 0.0, canPause = true, param1 = null)
{
	local order = BotOrderPrepare(bot, orderType, from, destEnt, destPos, destLookAtPos, holdTime, canPause, param1);
	if (!order)
		return -1;

	local scope = bot.GetScriptScope();
	scope.Orders.append(order);
	local queuePos = scope.Orders.len();

	Logger.Debug("[AI]" + bot.GetPlayerName() + " - Appended order (queue pos. " + queuePos + "): " + BotOrderToString(order));

	return queuePos;
}

// Insert an order to the first position of the bot's queue and replaces CurrentOrder if needed. No check on priorities
// Returns the bot's queue len after the operation, or -1 if bad bot/orderType
::Left4Bots.BotOrderInsert <- function (bot, orderType, from = null, destEnt = null, destPos = null, destLookAtPos = null, holdTime = 0.0, canPause = true, param1 = null)
{
	local order = BotOrderPrepare(bot, orderType, from, destEnt, destPos, destLookAtPos, holdTime, canPause, param1);
	if (!order)
		return -1;

	local scope = bot.GetScriptScope();
	if (scope.CurrentOrder)
	{
		scope.Orders.insert(0, scope.CurrentOrder);
		scope.CurrentOrder = order;

		if (scope.MoveType == AI_MOVE_TYPE.Order)
		{
			scope.MovePos = null; // Force a MOVE to the new destination
			scope.MovePosReal = null;
		}
	}
	else
		scope.Orders.insert(0, order);

	local queueLen = scope.Orders.len();
	Logger.Debug("[AI]" + bot.GetPlayerName() + " - Inserted order (queue len " + queueLen + "): " + BotOrderToString(order));

	scope.BotUnPause();

	return queueLen;
}

// Add an order to the bot's queue placing it in the right position according to the priorities and replacing CurrentOrder if needed
// Returns the order's position in the bot's queue (where 0 = set/replaced CurrentOrder, 1 = first position in the queue), or -1 if bad bot/orderType
::Left4Bots.BotOrderAdd <- function (bot, orderType, from = null, destEnt = null, destPos = null, destLookAtPos = null, holdTime = 0.0, canPause = true, param1 = null)
{
	local order = BotOrderPrepare(bot, orderType, from, destEnt, destPos, destLookAtPos, holdTime, canPause, param1);
	if (!order)
		return -1;

	local scope = bot.GetScriptScope();
	local idx;

	if (Settings.orders_no_queue && from != null)
	{
		scope.BotCancelOrders();
		idx = 0;
	}
	else
	{
		for (idx = 0; idx < scope.Orders.len(); idx++)
		{
			if (scope.Orders[idx].Priority < order.Priority)
				break;
		}
	}
	// idx now contains the queue index the new order should be inserted to

	if (idx == 0)
	{
		// If idx is 0 we must also check CurrentOrder and its priority
		if (!scope.CurrentOrder || scope.CurrentOrder.Priority < order.Priority)
		{
			// Either CurrentOrder was null or its priority was lower and must be replaced
			if (scope.CurrentOrder)
			{
				scope.Orders.insert(0, scope.CurrentOrder); // Shift CurrentOrder to the first pos of the queue
				scope.CurrentOrder = order; // Replace CurrentOrder

				if (scope.MoveType == AI_MOVE_TYPE.Order)
				{
					scope.MovePos = null; // Force a MOVE to the new destination
					scope.MovePosReal = null;
				}

				Logger.Debug("[AI]" + bot.GetPlayerName() + " - New order replaced CurrentOrder: " + BotOrderToString(order));
			}
			else
			{
				scope.CurrentOrder = order; // Set CurrentOrder

				Logger.Debug("[AI]" + bot.GetPlayerName() + " - New order set to CurrentOrder: " + BotOrderToString(order));
			}

			scope.BotUnPause();

			return 0;
		}

		// CurrentOrder must stay, just insert the new order to the first pos in the queue
		scope.Orders.insert(0, order);

		Logger.Debug("[AI]" + bot.GetPlayerName() + " - New order (queue pos. 0): " + BotOrderToString(order));

		return 1;
	}

	// If idx is >0 then CurrentOrder is not null and its priority is likely higher, so no need to check it
	scope.Orders.insert(idx, order); // Insert the new order to its pos in the queue

	Logger.Debug("[AI]" + bot.GetPlayerName() + " - New order (queue pos. " + idx + "): " + BotOrderToString(order));

	return (idx+1);
}

// Re-adds the given order to the bot's queue for a retry
::Left4Bots.BotOrderRetry <- function(bot, order)
{
	Logger.Debug("BotOrderRetry");

	if (!bot || !order || !bot.IsValid() || !IsPlayerABot(bot))
		return;

	Logger.Debug("BotOrderRetry - bot: " + bot.GetPlayerName() + " - order: " + order.OrderType);

	BotOrderAdd(bot, order.OrderType, order.From, order.DestEnt, order.DestPos, order.DestLookAtPos, order.HoldTime, order.CanPause); // Retry
}

// Returns the number of order of type 'orderType' (or any type if 'orderType' = null) in the bot's queue (including CurrentOrder), or -1 if invalid bot supplied
::Left4Bots.BotOrdersCount <- function (bot, orderType = null)
{
	if (!IsHandledBot(bot))
		return -1;

	local scope = bot.GetScriptScope();
	if (!orderType)
		return (scope.CurrentOrder != null).tointeger() + scope.Orders.len();

	local count = (scope.CurrentOrder && scope.CurrentOrder.OrderType == orderType).tointeger();
	for (local i = 0; i < scope.Orders.len(); i++)
	{
		if (scope.Orders[i].OrderType == orderType)
			count++;
	}
	return count;
}

// Returns a string representing the given order
::Left4Bots.BotOrderToString <- function (order)
{
	if (!order)
		return "[null]";

	local ret = "OrderType: " + order.OrderType + " - Priority: " + order.Priority + " - From: ";
	if (order.From)
	{
		if (order.From.IsValid())
			ret += order.From.GetPlayerName();
		else
			ret += "[Invalid Player]";
	}
	else
		ret += "[null]";
	if (order.DestEnt)
		ret += " - DestEnt: " + order.DestEnt;
	if (order.DestPos)
		ret += " - DestPos: " + order.DestPos;
	if (order.DestLookAtPos)
		ret += " - DestLookAtPos: " + order.DestLookAtPos;
	ret += " - DestRadius: " + order.DestRadius;
	ret += " - MaxSeparation: " + order.MaxSeparation;
	ret += " - HoldTime: " + order.HoldTime;
	ret += " - CanPause: " + order.CanPause;

	return ret;
}

// Returns a string representing the current state of the L4B2 AI
::Left4Bots.BotAIToString <- function (bot)
{
	local isBot = IsHandledBot(bot);
	local isL4D1Bot = IsHandledL4D1Bot(bot);

	if (!isBot && !isL4D1Bot)
		return "[null]";

	local ret = "--------------------------------------------------------------------- L4B2 AI DUMP ---------------------------------------------------------------------\n";

	local scope = bot.GetScriptScope();
	if (isL4D1Bot)
	{
		ret += "- L4D1 Bot: " + bot.GetPlayerName() + "\n";
		ret += "- UserId: " + scope.UserId + "\n";
		ret += "- CharId: " + scope.CharId + "\n";
		ret += "- FuncI: " + scope.FuncI + "\n";
		ret += "- Origin: " + scope.Origin + "\n";
		ret += "- CurTime: " + scope.CurTime + "\n";
		ret += "- ActiveWeapon: " + scope.ActiveWeapon + "\n";
		ret += "- ActiveWeaponId: " + scope.ActiveWeaponId + "\n";
		ret += "- ActiveWeaponSlot: " + scope.ActiveWeaponSlot + "\n";
		ret += "- MoveEnt: " + scope.MoveEnt + "\n";
		ret += "- MovePos: " + scope.MovePos + "\n";
		ret += "- MovePosReal: " + scope.MovePosReal + "\n";
		ret += "- MoveType: AI_MOVE_TYPE." + Left4Utils.TableKeyFromValue(getconsttable()["AI_MOVE_TYPE"], scope.MoveType) + "\n";
		ret += "- MoveTime: " + scope.MoveTime + "\n";
		ret += "- MoveTimeout: " + scope.MoveTimeout + "\n";
		ret += "- NeedMove: " + scope.NeedMove + "\n";
		ret += "- CanReset: " + scope.CanReset + "\n";
		ret += "- DelayedReset: " + scope.DelayedReset + "\n";
		ret += "- TimePickup: " + scope.TimePickup + "\n";
		ret += "- LastPickup: " + scope.LastPickup + "\n";
		ret += "- ThrowType: AI_THROW_TYPE." + Left4Utils.TableKeyFromValue(getconsttable()["AI_THROW_TYPE"], scope.ThrowType) + "\n";
		ret += "- ThrowTarget: " + scope.ThrowTarget + "\n";
		ret += "- ThrowStartedOn: " + scope.ThrowStartedOn + "\n";
		ret += "- PickupMoveEnt: " + scope.PickupMoveEnt + "\n";
		ret += "- PickupMoveTime (pick-up attempt started on): " + scope.PickupMoveTime + "\n";
		ret += "- Num. PickupSkip (ignored for pickups till give-up cooldown): " + scope.PickupSkip.len() + "\n";
		ret += "- PickupMoveDist (units to the item at the last MOVE progress check, -1 = none): " + scope.PickupMoveDist + " at " + scope.PickupMoveDistTime + "\n";
		ret += "- HurryUntil: " + scope.HurryUntil + "\n";
		ret += "- Paused: " + scope.Paused + "\n";
		ret += "\n- Num. WeapPref (" + scope.WeapPref.len() + "): ";
		for (local i = 0; i < scope.WeapPref.len(); i++)
		{
			if (i > 0)
				ret += ", ";
			ret += "[" + i + "]: " + scope.WeapPref[i].len();
		}
		ret += "\n- Num. WeaponsToSearch: " + scope.WeaponsToSearch.len() + "\n";
		ret += "- Num. UpgradesToSearch: " + scope.UpgradesToSearch.len() + "\n";
		ret += "- Num. DroppedPrimaries (ignored for pickups till swap cooldown): " + scope.DroppedPrimaries.len() + "\n";
	}
	else
	{
		ret += "- Bot: " + bot.GetPlayerName() + "\n";
		ret += "- UserId: " + scope.UserId + "\n";
		ret += "- CharId: " + scope.CharId + "\n";
		ret += "- FuncI: " + scope.FuncI + "\n";
		ret += "- Origin: " + scope.Origin + "\n";
		ret += "- CurTime: " + scope.CurTime + "\n";
		ret += "- ActiveWeapon: " + scope.ActiveWeapon + "\n";
		ret += "- ActiveWeaponId: " + scope.ActiveWeaponId + "\n";
		ret += "- ActiveWeaponSlot: " + scope.ActiveWeaponSlot + "\n";
		ret += "- MoveEnt: " + scope.MoveEnt + "\n";
		ret += "- MovePos: " + scope.MovePos + "\n";
		ret += "- MovePosReal: " + scope.MovePosReal + "\n";
		ret += "- MoveType: AI_MOVE_TYPE." + Left4Utils.TableKeyFromValue(getconsttable()["AI_MOVE_TYPE"], scope.MoveType) + "\n";
		ret += "- MoveTime: " + scope.MoveTime + "\n";
		ret += "- MoveTimeout: " + scope.MoveTimeout + "\n";
		ret += "- NeedMove: " + scope.NeedMove + "\n";
		ret += "- CanReset: " + scope.CanReset + "\n";
		ret += "- DelayedReset: " + scope.DelayedReset + "\n";
		ret += "- TimePickup: " + scope.TimePickup + "\n";
		ret += "- LastPickup: " + scope.LastPickup + "\n";
		ret += "- ThrowType: AI_THROW_TYPE." + Left4Utils.TableKeyFromValue(getconsttable()["AI_THROW_TYPE"], scope.ThrowType) + "\n";
		ret += "- ThrowTarget: " + scope.ThrowTarget + "\n";
		ret += "- ThrowStartedOn: " + scope.ThrowStartedOn + "\n";
		ret += "- PickupMoveEnt: " + scope.PickupMoveEnt + "\n";
		ret += "- PickupMoveTime (pick-up attempt started on): " + scope.PickupMoveTime + "\n";
		ret += "- Num. PickupSkip (ignored for pickups till give-up cooldown): " + scope.PickupSkip.len() + "\n";
		ret += "- PickupMoveDist (units to the item at the last MOVE progress check, -1 = none): " + scope.PickupMoveDist + " at " + scope.PickupMoveDistTime + "\n";
		ret += "- DoorEnt: " + scope.DoorEnt + "\n";
		ret += "- DoorZ: " + scope.DoorZ + "\n";
		ret += "- DoorAct: AI_DOOR_ACTION." + Left4Utils.TableKeyFromValue(getconsttable()["AI_DOOR_ACTION"], scope.DoorAct) + "\n";
		ret += "- Waiting: " + scope.Waiting + "\n";
		ret += "- SM_IsStuck: " + scope.SM_IsStuck + "\n";
		ret += "- SM_StuckPos: " + scope.SM_StuckPos + "\n";
		ret += "- SM_StuckTime: " + scope.SM_StuckTime + "\n";
		ret += "- SM_MoveTime: " + scope.SM_MoveTime + "\n";
		ret += "- CarryItem: " + scope.CarryItem + "\n";
		ret += "- CarryItemWeaponId: " + scope.CarryItemWeaponId + "\n";
		ret += "- HurryUntil: " + scope.HurryUntil + "\n";
		ret += "- Paused: " + scope.Paused + "\n";
		ret += "- CurrentOrder: " + BotOrderToString(scope.CurrentOrder) + "\n";
		ret += "- Queued Orders (" + scope.Orders.len() + "): ";
		for (local i = 0; i < scope.Orders.len(); i++)
		{
			if (i > 0)
				ret += ", ";
			ret += scope.Orders[i].OrderType;
		}
		ret += "\n- Num. WeapPref (" + scope.WeapPref.len() + "): ";
		for (local i = 0; i < scope.WeapPref.len(); i++)
		{
			if (i > 0)
				ret += ", ";
			ret += "[" + i + "]: " + scope.WeapPref[i].len();
		}
		ret += "\n- Num. WeaponsToSearch: " + scope.WeaponsToSearch.len() + "\n";
		ret += "- Num. UpgradesToSearch: " + scope.UpgradesToSearch.len() + "\n";
		ret += "- Num. DroppedPrimaries (ignored for pickups till swap cooldown): " + scope.DroppedPrimaries.len() + "\n";

		// TODO: print buttons disabled/forced, movetype etc.
	}

	ret += "--------------------------------------------------------------------------------------------------------------------------------------------------------";
	return ret;
}

// Does 'bot' have an order with the given parameters?
// true = yes, false = no, null = invalid bot
::Left4Bots.BotHasOrder <- function (bot, orderType, destEnt = null, destPos = null, destLookAtPos = null)
{
	if (!IsHandledBot(bot))
		return null;

	local scope = bot.GetScriptScope();
	if (scope.CurrentOrder && scope.CurrentOrder.OrderType == orderType && (!destEnt || scope.CurrentOrder.DestEnt == destEnt) && (!destPos || (scope.CurrentOrder.DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.CurrentOrder.DestLookAtPos - destLookAtPos).Length() < 2))
		return true;

	for (local i = 0; i < scope.Orders.len(); i++)
	{
		if (scope.Orders[i].OrderType == orderType && (!destEnt || scope.Orders[i].DestEnt == destEnt) && (!destPos || (scope.Orders[i].DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.Orders[i].DestLookAtPos - destLookAtPos).Length() < 2))
			return true;
	}

	return false;
}

// Does 'bot' have an auto (From = null) order with the given parameters?
// true = yes, false = no, null = invalid bot
::Left4Bots.BotHasAutoOrder <- function (bot, orderType, destEnt = null, destPos = null, destLookAtPos = null)
{
	if (!IsHandledBot(bot))
		return null;

	local scope = bot.GetScriptScope();
	if (scope.CurrentOrder && scope.CurrentOrder.From == null && scope.CurrentOrder.OrderType == orderType && (!destEnt || scope.CurrentOrder.DestEnt == destEnt) && (!destPos || (scope.CurrentOrder.DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.CurrentOrder.DestLookAtPos - destLookAtPos).Length() < 2))
		return true;

	for (local i = 0; i < scope.Orders.len(); i++)
	{
		if (scope.Orders[i].OrderType == orderType && scope.Orders[i].From == null && (!destEnt || scope.Orders[i].DestEnt == destEnt) && (!destPos || (scope.Orders[i].DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.Orders[i].DestLookAtPos - destLookAtPos).Length() < 2))
			return true;
	}

	return false;
}

// Does 'bot' have an order of type 'orderType'?
// true = yes, false = no, null = invalid bot
::Left4Bots.BotHasOrderOfType <- function (bot, orderType)
{
	if (!IsHandledBot(bot))
		return null;

	local scope = bot.GetScriptScope();
	if (scope.CurrentOrder && scope.CurrentOrder.OrderType == orderType)
		return true;

	for (local i = 0; i < scope.Orders.len(); i++)
	{
		if (scope.Orders[i].OrderType == orderType)
			return true;
	}

	return false;
}

// Does 'bot' have an order with a DestEnt of class 'destEntClass'?
// true = yes, false = no, null = invalid bot
::Left4Bots.BotHasOrderDestEnt <- function (bot, destEntClass)
{
	if (!IsHandledBot(bot))
		return null;

	local scope = bot.GetScriptScope();
	if (scope.CurrentOrder && scope.CurrentOrder.DestEnt && scope.CurrentOrder.DestEnt.GetClassname() == destEntClass)
		return true;

	for (local i = 0; i < scope.Orders.len(); i++)
	{
		if (scope.Orders[i].DestEnt && scope.Orders[i].DestEnt.GetClassname() == destEntClass)
			return true;
	}

	return false;
}

// Does any bot have any order with 'destEnt' as DestEnt?
::Left4Bots.BotsHaveOrderDestEnt <- function (destEnt)
{
	if (!destEnt || !destEnt.IsValid())
		return false;

	foreach (bot in Bots)
	{
		local scope = bot.GetScriptScope();
		if (scope.CurrentOrder && scope.CurrentOrder.DestEnt && scope.CurrentOrder.DestEnt.IsValid() && scope.CurrentOrder.DestEnt.GetEntityIndex() == destEnt.GetEntityIndex())
			return true;

		for (local i = 0; i < scope.Orders.len(); i++)
		{
			if (scope.Orders[i].DestEnt && scope.Orders[i].DestEnt.IsValid() && scope.Orders[i].DestEnt.GetEntityIndex() == destEnt.GetEntityIndex())
				return true;
		}
	}

	return false;
}

// Does any bot have any order with the given parameters?
::Left4Bots.BotsHaveOrder <- function (orderType, destEnt = null, destPos = null, destLookAtPos = null)
{
	foreach (bot in Bots)
	{
		local scope = bot.GetScriptScope();
		if (scope.CurrentOrder && scope.CurrentOrder.OrderType == orderType && (!destEnt || scope.CurrentOrder.DestEnt == destEnt) && (!destPos || (scope.CurrentOrder.DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.CurrentOrder.DestLookAtPos - destLookAtPos).Length() < 2))
			return true;

		for (local i = 0; i < scope.Orders.len(); i++)
		{
			if (scope.Orders[i].OrderType == orderType && (!destEnt || scope.Orders[i].DestEnt == destEnt) && (!destPos || (scope.Orders[i].DestPos - destPos).Length() < 2) && (!destLookAtPos || (scope.Orders[i].DestLookAtPos - destLookAtPos).Length() < 2))
				return true;
		}
	}

	return false;
}

// Is 'bot' executing a 'wait' order and actually in wait status?
// true = yes, false = no, null = invalid bot
::Left4Bots.BotIsWaiting <- function (bot)
{
	if (!IsHandledBot(bot))
		return null;

	local scope = bot.GetScriptScope();
	return (scope.CurrentOrder && scope.CurrentOrder.OrderType == "wait" && NetProps.GetPropInt(bot, "movetype") == 0);
}

// Starts an high priority MOVE command (mainly used for spit/charger dodging and such)
::Left4Bots.BotHighPriorityMove <- function (bot, destPos)
{
	if (!destPos || !IsHandledBot(bot))
	{
		Logger.Error("[AI]Can't execute High Priority MOVE; invalid bot/destination (bot: " + bot + " - destPos: " + destPos + ")");
		return false;
	}

	local scope = bot.GetScriptScope();

	if (scope.Waiting)
	{
		return false;
	}

	if (SurvivorCantMove(bot, scope.Waiting))
	{
		Logger.Debug("[AI]" + bot.GetPlayerName() + " can't execute High Priority MOVE now; bot can't move");
		return false;
	}

	scope.MoveType = AI_MOVE_TYPE.HighPriority;
	scope.MoveTime = Time();
	scope.MoveTimeout = Settings.move_hipri_timeout;
	scope.BotMoveTo(destPos, true);

	Logger.Debug("[AI]" + bot.GetPlayerName() + " - High Priority MOVE -> " + destPos);

	return true;
}

// Tells the bot to throw his throwable item at destPos
::Left4Bots.BotThrow <- function (bot, destPos)
{
	if (!destPos || !IsHandledBot(bot))
	{
		Logger.Error("[AI]Can't throw; invalid bot/destination (bot: " + bot + " - destPos: " + destPos + ")");
		return false;
	}

	local throwItem = Left4Utils.GetInventoryItemInSlot(bot, INV_SLOT_THROW);
	if (!throwItem || !throwItem.IsValid())
	{
		Logger.Debug("[AI]" + bot.GetPlayerName() + " can't throw; no throw item in inventory");
		return false;
	}

	local scope = bot.GetScriptScope();

	if (SurvivorCantMove(bot, scope.Waiting))
	{
		Logger.Debug("[AI]" + bot.GetPlayerName() + " can't throw now; bot can't move");
		return false;
	}

	scope.ThrowType = AI_THROW_TYPE.Manual;
	scope.ThrowTarget = destPos;
	scope.ThrowStartedOn = Time();

	// Need to disable the fire button until we are ready to throw (or throw is interrupted) otherwise the bot's vanilla AI can trigger the fire before our PressButton and the throw pos will be totally random
	NetProps.SetPropInt(bot, "m_afButtonDisabled", NetProps.GetPropInt(bot, "m_afButtonDisabled") | BUTTON_ATTACK);

	bot.SwitchToItem(throwItem.GetClassname());

	Logger.Debug("[AI]" + bot.GetPlayerName() + " - Throw (" + throwItem + ") -> " + destPos);

	return true;
}

//...


// ------ AI FUNCTIONS (the following functions will run int the scope of the bots entities)

// Main bot think function (splits the work of the entire think process in different frames so the think function isn't overloaded)
::Left4Bots.AIFuncs.BotThink_Main <- function ()
{
	// https://github.com/smilz0/Left4Bots/issues/2
	if (++FuncI > 5)
		FuncI = 1;

	Origin = self.GetOrigin();
	CurTime = Time();
	ActiveWeapon = self.GetActiveWeapon();
	ActiveWeaponId = 0;
	ActiveWeaponSlot = -1;
	if (ActiveWeapon)
	{
		ActiveWeaponId = Left4Utils.GetWeaponId(ActiveWeapon);
		ActiveWeaponSlot = Left4Utils.GetWeaponSlotById(ActiveWeaponId);
	}

	// handle switch logic
	L4B.EnforcePrimaryWeapon(self, ActiveWeapon);

	// Basically, all this CarryItem stuff is because some carriable items despawn as prop_physics and respawn as weapon_* and viceversa when picking/dropping them
	// and also because the game's "dropped" event does not trigger every time
	if (CarryItem)
	{
		if (CarryItem != ActiveWeapon || !CarryItem.IsValid())
		{
			if (ActiveWeaponSlot == 5)
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Carry item changed: " + CarryItem + " -> " + ActiveWeapon);

				if (L4B.Settings.carry_debug)
					Say(self, "Carry item changed: " + CarryItem + " -> " + ActiveWeapon, false);

				local isCarryOrder = false;
				local ordersToUpdate = BotGetOrders(null, null, ActiveWeaponId);
				foreach (orderToUpdate in ordersToUpdate)
				{
					if (orderToUpdate.DestEnt.IsValid())
					{
						if (orderToUpdate.DestEnt == ActiveWeapon)
						{
							L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " DestEnt has not changed: " + L4B.BotOrderToString(orderToUpdate));
							isCarryOrder = isCarryOrder || orderToUpdate.OrderType == "carry";
						}
						else
							L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Unrelated order: " + L4B.BotOrderToString(orderToUpdate));
					}
					else
					{
						orderToUpdate.DestEnt = ActiveWeapon;
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " DestEnt has been updated: " + L4B.BotOrderToString(orderToUpdate));
						isCarryOrder = isCarryOrder || orderToUpdate.OrderType == "carry";
					}
				}

				if (isCarryOrder)
					L4B.CarryItemStart(self);

				CarryItem = ActiveWeapon;
				CarryItemWeaponId = ActiveWeaponId;
			}
			else
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Carry item dropped: " + CarryItem);

				if (L4B.Settings.carry_debug)
					Say(self, "Carry item dropped: " + CarryItem, false);

				L4B.CarryItemStop(self);

				local ordersToUpdate = BotGetOrders(null, CarryItem, CarryItemWeaponId);
				foreach (orderToUpdate in ordersToUpdate)
				{
					if (orderToUpdate.OrderType == "scavenge" && orderToUpdate.DestPos)
					{
						orderToUpdate.DestPos = null;
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " DestPos has been reset: " + L4B.BotOrderToString(orderToUpdate));
					}

					if (CarryItem.IsValid())
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " dropped DestEnt is still valid: " + L4B.BotOrderToString(orderToUpdate));
					else
					{
						// Item dropped and no longer valid
						local newDestEnt = L4B.GetClosestCarriableByWeaponIdWhithin(Origin, CarryItemWeaponId, 350);
						if (newDestEnt)
						{
							orderToUpdate.DestEnt = newDestEnt;
							L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " DestEnt has been updated: " + L4B.BotOrderToString(orderToUpdate));
						}
						else
						{
							L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " DestEnt was lost. Cancelling the order: " + L4B.BotOrderToString(orderToUpdate));
							if (L4B.Settings.carry_debug)
								Say(self, orderToUpdate.OrderType + " item was lost", false);

							BotCancelOrder(orderToUpdate);
						}
					}
				}

				CarryItem = null;
				CarryItemWeaponId = 0;
			}
		}
	}
	else
	{
		if (ActiveWeaponSlot == 5)
		{
			CarryItem = ActiveWeapon;
			CarryItemWeaponId = ActiveWeaponId;

			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Carry item picked up: " + CarryItem);

			if (L4B.Settings.carry_debug)
				Say(self, "Carry item picked up: " + CarryItem, false);

			local isCarryOrder = false;
			local ordersToUpdate = BotGetOrders(null, null, CarryItemWeaponId);
			foreach (orderToUpdate in ordersToUpdate)
			{
				if (orderToUpdate.DestEnt.IsValid())
				{
					if (orderToUpdate.DestEnt == CarryItem)
					{
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " item DestEnt has not changed: " + L4B.BotOrderToString(orderToUpdate));
						isCarryOrder = isCarryOrder || orderToUpdate.OrderType == "carry";
					}
					else
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Unrelated order: " + L4B.BotOrderToString(orderToUpdate));
				}
				else
				{
					orderToUpdate.DestEnt = CarryItem;
					L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Order's " + orderToUpdate.OrderType + " item DestEnt has been updated: " + L4B.BotOrderToString(orderToUpdate));
					isCarryOrder = isCarryOrder || orderToUpdate.OrderType == "carry";
				}
			}

			if (isCarryOrder)
				L4B.CarryItemStart(self);
		}
	}

	// Can't do anything at the moment
	if (L4B.SurvivorCantMove(self, Waiting))
	{
		L4B.WitchAvoidance.SetCrossingWalk(self, false);
		if (!CanReset)
		{
			CanReset = true; // Now we can safely send RESET commands again

			L4B.Logger.Debug("Bot " + self.GetPlayerName() + " CanReset = true");

			// Delayed resets are executed as soon as we can reset again
			if (DelayedReset)
				BotReset(true);
		}
		if (AimType != AI_AIM_TYPE.None)
			BotUnSetAim();

		if (self.IsIncapacitated())
		{
			local tgt = L4B.FindBotNearestEnemy(self, Origin, L4B.Settings.manual_attack_radius, L4B.Settings.manual_attack_mindot);
			if (tgt)
			{
				BotSetAim(AI_AIM_TYPE.Shoot, tgt.ent, 0.01, 0, 0, tgt.head);
				BotAim();

				Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
			}
		}

		return L4B.Settings.bot_think_interval;
	}

	if (Airborne) // look at foot, simple way to fix the not fire bug
	{
		if (NetProps.GetPropEntity(self, "m_hGroundEntity"))
		{
			Left4Utils.BotLookAt(self, Origin);
			Airborne = false;
		}
		return L4B.Settings.bot_think_interval;
	}

	// Don't do anything if the bot is on a ladder or the mode hasn't started yet
	if (NetProps.GetPropInt(self, "movetype") == 9 /* MOVETYPE_LADDER */ || !L4B.ModeStarted)
		return L4B.Settings.bot_think_interval;

	//lxc exec here
	BotAim();

	// Don't do anything while frozen
	if ((NetProps.GetPropInt(self, "m_fFlags") & (1 << 5)))
	{
		// If the bot has FL_FROZEN flag set, CommandABot will fail even though it still returns true
		// Make sure to send at least one extra move command to the bot after the FL_FROZEN flag is unset
		if (MovePos)
			NeedMove = 2;

		return L4B.Settings.bot_think_interval;
	}

	if (L4B.Settings.fall_velocity_warp != 0 && self.GetVelocity().z <= (-L4B.Settings.fall_velocity_warp))
	{
		// https://github.com/smilz0/Left4Bots/issues/90
		local others = [];
		foreach (surv in L4B.GetOtherAliveSurvivors(UserId))
			others.append(surv);
		if (others.len() > 0)
		{
			local to = others[RandomInt(0, others.len() - 1)];
			if (to && to.IsValid())
			{
				self.SetVelocity(Vector(0,0,0));
				// need more step to avoid fall damage
				NetProps.SetPropInt(self, "m_fFlags", NetProps.GetPropInt(self, "m_fFlags") | 1); // 1 = FL_ONGROUND
				//lxc fix "warp" pos
				self.SetOrigin(to.IsHangingFromLedge() ? NetProps.GetPropVector(to, "m_hangStandPos") : to.GetOrigin());

				L4B.Logger.Info(self.GetPlayerName() + " has been teleported to " + to.GetPlayerName() + " while falling");

				return L4B.Settings.bot_think_interval;
			}
		}
	}

	// A runtime disable must cancel the forced leg, not the underlying order.
	if (WitchMovePlan && !L4B.WitchAvoidance.IsEnabled())
	{
		if (MoveType == AI_MOVE_TYPE.Order && (WitchMovePlan.kind != "direct" || WitchMovePlan.combatYield))
		{
			if (MovePosReal)
				BotReset();
			MovePosReal = null;
			NeedMove = 1; // Let the normal order tick send its original destination.
		}
		WitchMovePlan = null;
		L4B.WitchAvoidance.ReleasePass(self);
	}

	// Finish an admitted scripted crossing before order, pickup, or stuck logic can
	// replace its MOVE. Advance the waypoints on the main tick, not the order tick.
	if (MoveType == AI_MOVE_TYPE.Order && MovePos && WitchMovePlan)
	{
		local planner = L4B.WitchAvoidance;
		local insidePass = WitchMovePlan.kind == "detour" && planner.HasInsidePass(self, Origin, CurTime);
		if (insidePass || (CurrentOrder && (WitchMovePlan.kind == "probe" || planner.BlockerIsStartled(WitchMovePlan))))
		{
			BotMoveTo(MovePos);
			if (WitchMovePlan && (WitchMovePlan.kind == "probe" ||
				(WitchMovePlan.kind == "detour" && planner.HasInsidePass(self, Origin, CurTime))))
			{
				BotManualAttack();
				return L4B.Settings.bot_think_interval;
			}
		}
		if (!CurrentOrder)
			BotMoveReset(); // A cancelled order kept only its crossing, not its original destination.
	}

	if (L4B.Settings.stuck_detection)
		BotStuckMonitor();

	// HighPriority MOVEs are spit/charger dodging and such
	if (MovePos && MoveType == AI_MOVE_TYPE.HighPriority)
	{
		// Lets see if we reached our high priority destination...
		if ((Origin - MovePos).Length() <= L4B.Settings.move_end_radius)
		{
			// Yes, we did

			// No longer needed if we set sb_debug_apoproach_wait_time to something like 0.5 or even 0
			// BotReset();

			BotMoveReset();
			//MovePos = null;
			//MovePosReal = null;
			//MoveType = AI_MOVE_TYPE.None;
		}
		else if ((CurTime - MoveTime) >= MoveTimeout)
		{
			// No but the move timed out

			//BotReset();

			BotMoveReset();
			//MovePos = null;
			//MovePosReal = null;
			//MoveType = AI_MOVE_TYPE.None;
		}
		else
			BotMoveTo(MovePos); // No, keep moving
	}

	if (CurTime < HurryUntil) // TODO: Maybe we should also stop high priority moves
	{
		// "hurry" command was used
		BotThink_WitchVanilla();
		if (FuncI == 5)
			BotThink_Misc(); // Still need to trigger car alarms
		return L4B.Settings.bot_think_interval;
	}

	if (L4B.Settings.close_saferoom_door_highres)
		BotThink_Door();

	switch (FuncI)
	{
		case 1:
		{
			//lxc avoid interrupt other order
			// in test, although bot are throwing a grenade, he also turn to pickup item, then throw the grenade at feet.
			if (AimType <= AI_AIM_TYPE.Shoot)
				BotThink_Pickup();
			break;
		}
		case 2:
		{
			BotThink_Defib(); // TODO: turn this into an order
			break;
		}
		case 3:
		{
			BotThink_Throw();
			break;
		}
		case 4:
		{
			BotThink_Orders();
			break;
		}
		case 5:
		{
			if (!L4B.Settings.close_saferoom_door_highres)
				BotThink_Door();

			BotThink_Misc();
			break;
		}
	}

	BotThink_WitchVanilla();
	BotManualAttack();

	return L4B.Settings.bot_think_interval;
}

// Main bot think function for the extra L4D1 bots
::Left4Bots.AIFuncs.BotThink_Main_L4D1 <- function ()
{
	// https://github.com/smilz0/Left4Bots/issues/2
	if (++FuncI > 5)
		FuncI = 1;

	Origin = self.GetOrigin();
	CurTime = Time();
	ActiveWeapon = self.GetActiveWeapon();
	ActiveWeaponId = 0;
	ActiveWeaponSlot = -1;
	if (ActiveWeapon)
	{
		ActiveWeaponId = Left4Utils.GetWeaponId(ActiveWeapon);
		ActiveWeaponSlot = Left4Utils.GetWeaponSlotById(ActiveWeaponId);
	}

	// handle switch logic
	L4B.EnforcePrimaryWeapon(self, ActiveWeapon);

	// Can't do anything at the moment
	if (L4B.SurvivorCantMove(self, Waiting))
	{
		L4B.WitchAvoidance.SetCrossingWalk(self, false);
		if (!CanReset)
		{
			CanReset = true; // Now we can safely send RESET commands again

			L4B.Logger.Debug("L4D1 Bot " + self.GetPlayerName() + " CanReset = true");

			// Delayed resets are executed as soon as we can reset again
			if (DelayedReset)
				BotReset(true);
		}
		if (AimType != AI_AIM_TYPE.None)
			BotUnSetAim();

		return L4B.Settings.bot_think_interval;
	}

	if (Airborne) // look at foot, simple way to fix the not fire bug
	{
		if (NetProps.GetPropEntity(self, "m_hGroundEntity"))
		{
			Left4Utils.BotLookAt(self, Origin);
			Airborne = false;
		}
		return L4B.Settings.bot_think_interval;
	}

	// Don't do anything if the bot is on a ladder or the mode hasn't started yet
	if (NetProps.GetPropInt(self, "movetype") == 9 /* MOVETYPE_LADDER */ || !L4B.ModeStarted)
		return L4B.Settings.bot_think_interval;

	//lxc exec here
	BotAim();

	// Don't do anything while frozen
	if ((NetProps.GetPropInt(self, "m_fFlags") & (1 << 5)))
	{
		// If the bot has FL_FROZEN flag set, CommandABot will fail even though it still returns true
		// Make sure to send at least one extra move command to the bot after the FL_FROZEN flag is unset
		if (MovePos)
			NeedMove = 2;

		return L4B.Settings.bot_think_interval;
	}

	//if (L4B.Settings.stuck_detection)
	//	BotStuckMonitor();

	switch (FuncI)
	{
		case 1:
		{
			//lxc avoid interrupt other order
			if (AimType <= AI_AIM_TYPE.Shoot)
				BotThink_Pickup();
			break;
		}
		case 3:
		{
			BotThink_Throw();
			break;
		}
		case 5:
		{
			BotManualAttack();
			break;
		}
	}

	BotThink_WitchVanilla();
	return L4B.Settings.bot_think_interval;
}

// Ignore the given item as a pick-up for a while (see pickups_giveup_cooldown): we gave up on it, so the bot
// shouldn't choose it as its pick-up target again right away, or it would walk back and forth between it and the
// next item it wants and end up stuck between the two
::Left4Bots.AIFuncs.BotSkipPickup <- function (item)
{
	// Forget the ones that are old enough to be picked up again (also frees the entity indexes, which can be reused)
	local expired = [];
	foreach (entIndex, skipUntil in PickupSkip)
	{
		if (CurTime >= skipUntil)
			expired.append(entIndex);
	}
	foreach (entIndex in expired)
		delete PickupSkip[entIndex];

	if (L4B.Settings.pickups_giveup_cooldown <= 0 || !item || !item.IsValid())
		return;

	PickupSkip[item.GetEntityIndex()] <- CurTime + L4B.Settings.pickups_giveup_cooldown;
}

// Start (or keep) the pick-up MOVE for the given item, keeping the attempt clock (PickupMoveEnt/PickupMoveTime)
// in sync with it. Only one item can own the pick-up MOVE at a time and its attempt has to be over before another
// item takes it over: two different pick-up destinations issued at every think (two items the bot wants, or the
// pick-up think and another think function) is what made the bots oscillate between them and get stuck
// Returns true if we are (now) moving for the item
::Left4Bots.AIFuncs.BotPickupMoveTo <- function (item, movetype, reason = "pickups")
{
	// Don't interrupt a committed pass for an optional item. Pickups within use range
	// don't need this MOVE and still work.
	if (WitchVanilla.kind == "detour")
		return false;

	// The item we are already moving for stays valid even if another bot just claimed it (0.2 s skip_use), we just
	// wait it out; a *new* item has to be free
	if (!item || !item.IsValid() || !L4B.IsValidPickup(item, MoveEnt == item))
		return false;

	if (MoveType > movetype)
		return false; // Do not move for the item if there is an ongoing MOVE with higher priority

	if (MoveEnt != item && MoveEnt != null && MoveEnt.IsValid() && PickupMoveEnt == MoveEnt
		&& L4B.Settings.pickups_failsafe_delay > 0 && (CurTime - PickupMoveTime) < L4B.Settings.pickups_failsafe_delay)
		return false; // Another item's pick-up attempt is still going: don't steal its MOVE

	// Do we already have a MOVE going for this very item?
	local keeping = MoveType == movetype && MoveEnt == item && MovePos != null;

	MoveType = movetype;
	MoveEnt = item;

	if (!PickupMoveEnt || !PickupMoveEnt.IsValid() || PickupMoveEnt != item)
	{
		PickupMoveEnt = item;
		PickupMoveTime = CurTime;
		PickupMoveDist = -1;
	}

	local force = !keeping;

	if (keeping)
	{
		// Handing the bot the same MOVE command over and over is what gets it stuck in front of the item: every
		// MOVE_TO restarts its approach, so refreshing it ~6 times a second means it never completes it. We only
		// re-send the command when the bot isn't getting any closer to the item (its own AI overrode our command,
		// e.g. by following the flow), and at most once a second. BotMoveTo/Nav has its own 0.5 s throttle too,
		// and it does send an updated destination when the item itself moved (physics items)
		local dist = (Origin - MoveEnt.GetCenter()).Length();

		if (PickupMoveDist < 0 || (PickupMoveDist - dist) >= 10) // Got at least 10 units closer: keep the command we gave
		{
			PickupMoveDist = dist;
			PickupMoveDistTime = CurTime;
		}
		else if ((CurTime - PickupMoveDistTime) >= 1.0)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Not getting closer to " + MoveEnt + " (" + dist.tointeger() + " units): giving the MOVE again");

			PickupMoveDist = dist;
			PickupMoveDistTime = CurTime;
			force = true;
		}
	}

	if (L4B.Settings.moveto_nav)
		BotMoveToNav(MoveEnt.GetOrigin(), force);
	else
		BotMoveTo(MoveEnt.GetOrigin(), force);

	// Logged only when the destination item actually changes: if the console shows this line alternating between
	// two items, something is still taking the pick-up MOVE over (the reason says which of our two pick-up logics)
	if (!keeping)
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Started moving for: " + MoveEnt + " (" + reason + ")");

	return true;
}

// Handles the bot's items pick-up logic
::Left4Bots.AIFuncs.BotThink_Pickup <- function ()
{
	if ((CurTime - TimePickup) < L4B.Settings.pickups_min_interval)
		return;

	// Don't do this here. Let the bot pick up items that can be picked up directly (without a MOVE command) even if we are moving for something else
	//if (MoveType > AI_MOVE_TYPE.Pickup)
	//	return; // Do nothing if there is an ongoing MOVE with higher priority

	local pickupMovetype = Left4Bots.Bots.len() >= Left4Bots.Survivors.len() ? AI_MOVE_TYPE.PickupHigh : AI_MOVE_TYPE.Pickup;

	local failsafeOn = L4B.Settings.pickups_failsafe_delay > 0;

	// The item our pick-up MOVE is going to, if any. The attempt clock only runs while we own the pick-up MOVE for
	// that exact item, so an item the bot never went after is never force-picked up
	local chasing = null;
	if (MoveType == pickupMovetype && L4B.IsValidPickup(MoveEnt, true))
		chasing = MoveEnt;

	if (chasing == null)
	{
		// We don't own a pick-up MOVE (nothing was chosen yet, an order/defib/door took the MOVE over, the item is
		// gone...): any previous attempt is over. Without this the clock of an interrupted attempt would still be
		// running when we go back for the same item, and it would be force-picked up from wherever we are standing
		PickupMoveEnt = null;
		PickupMoveTime = 0;
	}

	local pickupAttempt = chasing != null && PickupMoveEnt == chasing ? CurTime - PickupMoveTime : 0;

	// While the attempt is going we are committed to the item: we neither drop the MOVE (the give-up conditions
	// below) nor let another item take it over (BotPickupMoveTo). Choosing the "nearest" item again at every think
	// did exactly that: with 2+ items to pick up the target flipped every few ticks and each flip restarted the
	// attempt clock, so neither the commitment nor the failsafe ever had time to trigger and the bot oscillated
	// between the items without ever getting either of them
	local pickupCommitted = failsafeOn && chasing != null && pickupAttempt < L4B.Settings.pickups_failsafe_delay;

	local pickup = null;
	local pickupFailsafe = false;

	if (failsafeOn && chasing != null && !pickupCommitted)
	{
		// The attempt on the item we were chasing is over and we still don't have it. pickups_failsafe_delay is a
		// stall timeout: PickupMoveDistTime only moves when the bot closed in on the item, so an item that
		// takes a while to walk to (a detour) just gets another attempt window, while an item the bot can't reach
		// ends up force-picked up (if visible) or given up on
		if (!L4B.IsValidPickup(chasing))
		{
			// Someone is taking it right now (PickupFailsafe puts a 0.2 s "skip_use" claim on the item). That's not
			// a reason to give up on the item nor to switch to another one, so just wait it out: keep the MOVE and
			// start a new attempt window
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - " + chasing + " is being taken by someone else: waiting for it");

			PickupMoveTime = CurTime;
			pickup = chasing;
		}
		else if (PickupMoveDist < 0 || (CurTime - PickupMoveDistTime) >= L4B.Settings.pickups_failsafe_delay)
		{
			// No closer than we were a full attempt window ago: this is as close as the bot gets. Force the pick-up
			// if it can see the item, otherwise give up on it (ignore list) so it stops walking into the obstacle
			if (L4B.CanTraceToPickup(self, chasing))
			{
				pickup = chasing;
				pickupFailsafe = true;
			}
			else
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Gave up on " + chasing + " after " + pickupAttempt.tointeger() + "s without getting closer (can't see it anymore): resetting MOVE");

				BotSkipPickup(chasing);
				BotMoveReset();

				return;
			}
		}
		else
		{
			// Still getting closer to it: another attempt window, no need to pick it up from a distance
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Still walking to " + chasing + ": another " + L4B.Settings.pickups_failsafe_delay.tointeger() + "s");

			PickupMoveTime = CurTime;
			pickup = chasing;
		}
	}
	else if (pickupCommitted)
		pickup = chasing; // Committed: we keep going for the same item, no matter which one happens to be nearest now
	else
	{
		pickup = BotGetNearestPickupWithin(L4B.Settings.pickups_scan_radius);
		if (!pickup && MoveType == pickupMovetype && L4B.IsValidPickup(MoveEnt) && (self.GetCenter() - MoveEnt.GetCenter()).Length() <= L4B.Settings.pickups_scan_radius)
			pickup = MoveEnt; // We have no visible pickup nearby at the moment but, if we already got a MoveEnt we are moving to and it's still valid, we'll stick to it even if we can't see it
	}

	if (!pickup)
	{
		// No item to pick up

		if (MoveType == pickupMovetype)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - No item to pick up; resetting previous pick-up MOVE");

			// We were moving for a pick-up tho, so we must reset
			BotMoveReset();
		}
		return;
	}

	// Is the item close enough? (or is our pick-up attempt over and we can see the item? pickupFailsafe)
	// The strict IsValidPickup: another bot may have just claimed the item (0.2 s), we keep moving for it but we
	// don't press USE on it while it's claimed, or two bots end up fighting over it and switching to other items
	if (L4B.IsValidPickup(pickup) && (pickupFailsafe || (self.GetCenter() - pickup.GetCenter()).Length() <= L4B.Settings.pickups_pick_range || L4B.CanUseTo(self, pickup, false))) // There is a cvar (player_use_radius 96) but idk how the distance is calculated, seems not to be from the player's origin or center
	{
		// Yes, pick it up. With the failsafe, PickupFailsafe fires USE on the item directly so the distance doesn't matter
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Picking up: " + pickup + (pickupFailsafe ? " (failsafe, after " + pickupAttempt.tointeger() + "s)" : ""));

		// After this item, wait till WeaponsToSearch gets updated before picking up anything else
		WeaponsToSearch.clear();

		// If we are picking up a primary weapon, the one we have in that slot is going to end up on the ground right at our
		// feet. Take note of it so that we don't pick it (or any other one we dropped before) right back up, see BotGetNearestPickupWithin
		if (Left4Utils.GetWeaponSlotById(Left4Utils.GetWeaponId(pickup)) == 0)
		{
			local priWeapon = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PRIMARY);
			if (priWeapon != null && priWeapon.IsValid())
				DroppedPrimaries[priWeapon.GetEntityIndex()] <- CurTime;
		}

		// Forget the ones that are old enough to be picked up again (also frees the entity indexes, which can be reused)
		local expired = [];
		foreach (entIndex, dropTime in DroppedPrimaries)
		{
			if (CurTime - dropTime >= L4B.Settings.pickups_wep_swap_cooldown)
				expired.append(entIndex);
		}
		foreach (entIndex in expired)
			delete DroppedPrimaries[entIndex];

		TimePickup = CurTime;
		PickupMoveEnt = null;
		PickupMoveTime = 0;

		if (pickupFailsafe)
			// We just forced the item into our inventory from a distance: ignore it for a while, so that if the
			// forced pick-up didn't take (item we can see but can't reach) we don't start chasing it again at once
			BotSkipPickup(pickup);
		else if (pickup.GetEntityIndex() in PickupSkip)
			// The item is (about to be) ours, no need to keep ignoring it
			delete PickupSkip[pickup.GetEntityIndex()];

		L4B.PickupFailsafe(self, pickup);
		L4B.PlayerPressButton(self, BUTTON_USE, 0.0, pickup, 0, 0, true);

		if (MoveType == pickupMovetype)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Item picked up: resetting MOVE");

			// Reset if we were moving for this item
			BotMoveReset();
		}
		// else means that we picked up an item while moving for something else

		// We are done with this item
		return;
	}

	// So, we have an item to pickup but it's not close enough yet. Should we move for it?

	if (Waiting)
		return;

	// Do it here
	if (MoveType > pickupMovetype)
		return; // Do not move for the item if there is an ongoing MOVE with higher priority

	// Don't move for the item if finale escape started or there are teammates who need help.
	// BotShouldStartPause (our own pause/meds state) is only checked when we aren't committed: it toggles every few
	// ticks, so aborting an ongoing attempt with it is another way to make the bots never reach an item
	// if (BotIsInPause()) // TODO: Should we?
	if (L4B.EscapeStarted || L4B.SurvivorsHeldOrIncapped() || (!pickupCommitted && L4B.BotShouldStartPause(self, UserId, Origin, SM_IsStuck, false, false, 0)))
	{
		if (MoveType == pickupMovetype)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Teammates need help: resetting MOVE");

			// Reset if we were moving for this item. The item doesn't go on the ignore list: this condition is
			// about the team, not about the item, and burning every item around while it lasts is what made the
			// bots run through them one after the other without getting any of them
			BotMoveReset();
		}
		return;
	}

	// We only give up an item because we are too far from the other survivors once our pick-up attempt is
	// over. While it's still going we commit to the item: going back for it moves the bot away from the team,
	// so dropping the pick-up here would just make the bot advance along the flow, spot the item again, go
	// back for it, fall behind again... forever
	if (!pickupCommitted && L4B.CheckSeparation_Pickup(UserId))
	{
		if (MoveType == pickupMovetype)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Too far from the team: resetting MOVE");

			// Same as above: give up on the item for a while, restarting the chase on the next think is what made
			// the bot walk back and forth between the item and the team
			BotSkipPickup(pickup);

			// Reset if we were moving for this item
			BotMoveReset();
		}
		return;
	}

	local allBots = true;
	foreach (surv in Left4Bots.GetOtherAliveSurvivors(UserId))
	{
		if (!IsPlayerABot(surv))
		{
			allBots = false;
			break;
		}
	}

	// Special infected, tanks and witches always stop the scavenging. The "commons around me" conditions, on the
	// other hand, are true most of the time for a bot in an all-bot game (m_hasVisibleThreats is set whenever the
	// bot has a common in sight), so they only stop us from starting a new pick-up: dropping the MOVE with them at
	// every think is what made the bots never commit to an item (pickups_failsafe_delay had no effect because the
	// attempt was killed before it could ever run)
	local dangerHard = Left4Bots.HasVisibleSpecialInfectedWithin(self, Origin, 400) || Left4Bots.HasTanksWithin(Origin, 800) || Left4Bots.HasWitchesWithin(Origin, 300, 100);
	local dangerSoft = allBots && (NetProps.GetPropInt(self, "m_hasVisibleThreats") || Left4Bots.HasAngryCommonsWithin(Origin, 3, 400, 100));

	if (dangerHard || (!pickupCommitted && dangerSoft)) {
		if (MoveType == pickupMovetype)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Too much danger to scavenge: resetting MOVE");

			// Reset if we were moving for this item, without ignoring it: the danger is transient and we'll go back
			// for the item as soon as it passes
			BotMoveReset();
		}
		return;
	}

	local flowDistance = GetFlowDistanceForPosition(pickup.GetOrigin()) - GetFlowDistanceForPosition(self.GetOrigin());

	// Same as the separation check above: an ongoing pick-up attempt is not dropped because the item is
	// behind us, the attempt ends via the failsafe pick-up (if the item is visible) or when it expires
	if (flowDistance < 0 && !pickupCommitted) {
		if ((allBots && !L4B.CanTraceToPickup(self, pickup)) || flowDistance < (-300)) {
			if (MoveType == pickupMovetype)
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Pickup is too far backwards");

				// Ignore the item for a while, so the bot keeps walking along the flow instead of turning back for
				// it on the next think
				BotSkipPickup(pickup);

				// Reset if we were moving for this item
				BotMoveReset();
			}
			return;
		}
	}
	
	// Start the MOVE for this item or keep the one we already have going (with its attempt clock)
	BotPickupMoveTo(pickup, pickupMovetype, "scan");
}

// Handles the bot's defib logic
::Left4Bots.AIFuncs.BotThink_Defib <- function ()
{
	if (Waiting)
		return;

	if (MoveType > AI_MOVE_TYPE.Defib)
		return; // Do nothing if there is an ongoing MOVE with higher priority

	if (L4B.IsSomeoneElseHolding(UserId, "weapon_defibrillator"))
	{
		// Someone else is holding a defibrillator, likely they are already about to defib the dead one

		if (MoveType == AI_MOVE_TYPE.Defib)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Someone else is about to defib; resetting");

			BotMoveReset();
		}
		return;
	}

	if (MoveType != AI_MOVE_TYPE.Defib)
	{
		// We aren't executing any defib atm

		// Is there any survivor_death_model we can actually defib?
		local death = null;
		if (Left4Utils.HasDefib(self))
			death = L4B.GetNearestDeathModelWithin(self, Origin, L4B.Settings.deads_scan_radius, L4B.Settings.deads_scan_maxaltdiff); // If we have a defibrillator we'll search the nearest death model within a certain radius
		else
			death = L4B.GetNearestDeathModelWithDefibWithin(self, Origin, L4B.Settings.deads_scan_radius, L4B.Settings.deads_scan_maxaltdiff); // Otherwise we'll search the nearest death model within a certain radius with a defibrillator nearby

		if (!death || !death.IsValid())
			return; // No one to defib

		// TODO?
		//if (L4B.HasAngryCommonsWithin(orig, 3, 100) != false || Left4Utils.HasSpecialInfectedWithin(self, 400) || L4B.SurvivorsHeldOrIncapped())
		if (BotIsInPause()) // TODO: maxSeparation
			return;

		MoveType = AI_MOVE_TYPE.Defib;
		MoveEnt = death;

		if (L4B.Settings.moveto_nav)
			BotMoveToNav(MoveEnt.GetOrigin(), true);
		else
			BotMoveTo(MoveEnt.GetOrigin(), true);

		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Started moving for: " + MoveEnt);

		return;
	}

	// We are already moving for a survivor_death_model

	// TODO?
	//if (L4B.HasAngryCommonsWithin(orig, 3, 100) != false || Left4Utils.HasSpecialInfectedWithin(self, 400) || L4B.SurvivorsHeldOrIncapped())
	if (BotIsInPause()) // TODO: maxSeparation
		return;

	// Reset if our destination survivor_death_model is no longer valid
	if (!MovePos || !MoveEnt || !MoveEnt.IsValid())
	{
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Dest death model no longer valid; resetting");

		BotMoveReset();

		return;
	}

	// Destination survivor_death_model is still there and no one is defibbing it, let's see if we reached it
	//if ((Origin - MovePos).Length() <= L4B.Settings.move_end_radius_defib)
	if ((Origin - MoveEnt.GetOrigin()).Length() <= Convars.GetFloat("player_use_radius")) // Only need check this distance
	{
		// We reached the dead survivor, but do we have a defibrillator?
		if (!Left4Utils.HasDefib(self))
		{
			// Nope, but we are supposed to find it here
			local defib = L4B.FindDefibPickupWithin(MoveEnt.GetOrigin());
			if (!defib)
			{
				// We don't have a defib and we came for a death model with defib nearby that is no longer available, so let's reset

				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Dest death had a defib nearby but it's no longer available; resetting");

				BotMoveReset();

				return;
			}

			DoEntFire("!self", "Use", "", 0, self, defib);

			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Picked up a defib near the death model");

			// Do nothing until the defib is fully in our inventory
		}
		else
		{
			// We either came here with a defibrillator or we picked it up here, but are we holding it?
			if (ActiveWeapon && ActiveWeapon.GetClassname() == "weapon_defibrillator")
			{
				// Yes, but can we use it right now?
				if (CurTime > NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack") + 0.1) // <- Add a little delay or the animation will be bugged
					L4B.PlayerPressButton(self, BUTTON_ATTACK, 0, MoveEnt.GetCenter(), 0, 0, true); // Yes
			}
			else if (ActiveWeapon && ActiveWeapon.GetClassname() != "weapon_pain_pills" && ActiveWeapon.GetClassname() != "weapon_adrenaline") // We'll run into an infinite switch loop if the vanilla AI wants to use pills/adrenaline
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - About to start defib");

				self.SwitchToItem("weapon_defibrillator");
			}
		}
	}
	else
	{
		if (L4B.Settings.moveto_nav)
			BotMoveToNav(MoveEnt.GetOrigin()); // Not there yet, keep moving
		else
			BotMoveTo(MoveEnt.GetOrigin()); // Not there yet, keep moving
	}
}

// Handles the bot's items give and nades throw logics
::Left4Bots.AIFuncs.BotThink_Throw <- function ()
{
	// Handle give items
	foreach (surv in L4B.GetOtherAliveSurvivors(UserId))
	{
		if (surv && surv.IsValid() && NetProps.GetPropInt(surv, "m_iTeamNum") == TEAM_SURVIVORS && !L4B.SurvivorCantMove(surv, Waiting) && (Origin - surv.GetOrigin()).Length() <= L4B.Settings.give_max_range)
		{
			if (!IsPlayerABot(surv))
			{
				// Then try with pills and adrenaline
				if (L4B.GiveInventoryItem(self, surv, INV_SLOT_PILLS))
					break; // Don't do anything else if the give succedes

				// Try give a throwable
				if (L4B.GiveInventoryItem(self, surv, INV_SLOT_THROW))
					break; // Don't do anything else if the give succedes

				// Last try with medkits / defib / upgrade packs
				if (L4B.GiveInventoryItem(self, surv, INV_SLOT_MEDKIT))
					break; // Don't do anything else if the give succedes
			}
			else
			{
				if (Left4Utils.HasMedkit(self) && !Left4Utils.HasMedkit(surv) && !self.IsOnThirdStrike() && (surv.GetHealth() < self.GetHealth() || surv.IsOnThirdStrike()) && Left4Bots.BotTradeInventoryItem(self, surv, INV_SLOT_MEDKIT))
					break;

				if (Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PILLS) && !Left4Utils.GetInventoryItemInSlot(surv, INV_SLOT_PILLS) && surv.GetHealth() + surv.GetHealthBuffer() < self.GetHealth() + self.GetHealthBuffer() && Left4Bots.BotTradeInventoryItem(self, surv, INV_SLOT_PILLS))
					break;
			}
		}
	}

	// Handle throw nades
	if ((ThrowStartedOn && (CurTime - ThrowStartedOn) > 5.0) || L4B.SurvivorCantMove(self, Waiting))
	{
		// Reset last attempted throw if takes too long (likely we got interrupted while switching) or bot can't move (probably got pinned)
		ThrowType = AI_THROW_TYPE.None;
		ThrowTarget = null;
		ThrowStartedOn = 0;

		// Don't forget to re-enable the fire button
		NetProps.SetPropInt(self, "m_afButtonDisabled", NetProps.GetPropInt(self, "m_afButtonDisabled") & (~BUTTON_ATTACK));

		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Throw expired");
	}

	local heldClass = null;
	if (ActiveWeapon && ActiveWeapon.IsValid())
		heldClass = ActiveWeapon.GetClassname();

	if (heldClass && (heldClass == "weapon_molotov" || heldClass == "weapon_pipe_bomb" || heldClass == "weapon_vomitjar"))
	{
		// Probably we're about to throw this. Let's see if we can...
		if (CurTime >= NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack"))
		{
			if (ThrowTarget && L4B.ShouldStillThrow(self, UserId, Origin, ThrowType, ThrowTarget, heldClass))
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Throw finalization - ThrowType: " + ThrowType + " - ThrowTarget: " + ThrowTarget);

				// Don't forget to re-enable the fire button
				NetProps.SetPropInt(self, "m_afButtonDisabled", NetProps.GetPropInt(self, "m_afButtonDisabled") & (~BUTTON_ATTACK));

				switch (ThrowType)
				{
					case AI_THROW_TYPE.Tank:
					{
						L4B.PlayerPressButton(self, BUTTON_ATTACK, 0.0, ThrowTarget, L4B.Settings.tank_throw_deltapitch, 0, true, 1);
						break;
					}
					case AI_THROW_TYPE.Horde:
					{
						L4B.PlayerPressButton(self, BUTTON_ATTACK, 0.0, ThrowTarget, L4B.Settings.throw_nade_deltapitch, 0, true, 1);
						break;
					}
					case AI_THROW_TYPE.Manual:
					{
						L4B.PlayerPressButton(self, BUTTON_ATTACK, 0.0, ThrowTarget, L4B.Settings.throw_nade_deltapitch, 0, true, 1);
						break;
					}
					default: // None
					{
						// Not supposed to happen, but..
						L4B.BotSwitchToAnotherWeapon(self);
					}
				}

				ThrowType = AI_THROW_TYPE.None;
				ThrowTarget = null;
				ThrowStartedOn = 0;
			}
			else if (AimType != AI_AIM_TYPE.Throw) // Don't think invalid if we are throwing, this fixes the switching loop in high tickrate game
			{
				// We no longer have a valid throw target
				ThrowType = AI_THROW_TYPE.None;
				ThrowTarget = null;
				ThrowStartedOn = 0;

				// Don't forget to re-enable the fire button
				NetProps.SetPropInt(self, "m_afButtonDisabled", NetProps.GetPropInt(self, "m_afButtonDisabled") & (~BUTTON_ATTACK));

				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Throw no longer valid");

				L4B.BotSwitchToAnotherWeapon(self);
			}
		}
	}
	else if (ThrowType == AI_THROW_TYPE.None && !ThrowTarget) // Only if there is no ongoing throw
	{
		local throwItem = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_THROW);
		if (throwItem && throwItem.IsValid())
		{
			local itemClass = throwItem.GetClassname();

			// Do we have a throw target?
			ThrowTarget = L4B.GetThrowTarget(self, UserId, Origin, itemClass);
			if (ThrowTarget)
			{
				if ((typeof ThrowTarget) == "instance")
					ThrowType = AI_THROW_TYPE.Tank;
				else
					ThrowType = AI_THROW_TYPE.Horde;
				ThrowStartedOn = CurTime;

				// Need to disable the fire button until we are ready to throw (or throw is interrupted) otherwise the bot's vanilla AI can trigger the fire before our PressButton and the throw pos will be totally random
				NetProps.SetPropInt(self, "m_afButtonDisabled", NetProps.GetPropInt(self, "m_afButtonDisabled") | BUTTON_ATTACK);

				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Throw (" + itemClass + ") -> " + ThrowTarget);

				self.SwitchToItem(itemClass); // Yes, switch to the throw item
			}
		}
	}
}

// Handles the bot's orders execution logic
::Left4Bots.AIFuncs.BotThink_Orders <- function ()
{
	if (MoveType > AI_MOVE_TYPE.Order)
		return; // Do nothing if there is an ongoing MOVE with higher priority

	if (!CurrentOrder && Orders.len() > 0)
	{
		CurrentOrder = Orders.remove(0); // Get the next order to execute and remove it from the FIFO queue

		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - New CurrentOrder: " + L4B.BotOrderToString(CurrentOrder));
	}

	if (!CurrentOrder)
		return; // Nothing to do

	if (CurrentOrder.OrderType == "carry" && CarryItem == CurrentOrder.DestEnt)
	{
		// We're holding our carry item. Do nothing but handle the pauses
		BotIsInPause(CurrentOrder.CanPause, false, false, CurrentOrder.MaxSeparation);
		return;
	}

	if (CurrentOrder.DestEnt && !L4B.IsValidUseItem(CurrentOrder.DestEnt, (CurrentOrder.OrderType == "scavenge" || CurrentOrder.OrderType == "carry") ? self : null))
	{
		// Order's DestEnt is no longer valid or it was picked up by someone. Cancel this order
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - CurrentOrder's DestEnt is no longer valid: " + L4B.BotOrderToString(CurrentOrder));

		BotCancelCurrentOrder();

		return;
	}

	// Execute CurrentOrder

	if (CurrentOrder.OrderType == "follow")
	{
		if (CurrentOrder.DestEnt.IsDead())
		{
			// no sense in "following" dead player, cancel order
			BotCancelCurrentOrder();
			return;
		}

		if (BotIsInPause(CurrentOrder.CanPause, false, false, CurrentOrder.MaxSeparation, CurrentOrder.DestEnt, L4B.Settings.follow_pause_radius, !BotUsesWitchAvoidance()))
			return;
	}
	else
	{
		if (BotIsInPause(CurrentOrder.CanPause, CurrentOrder.OrderType == "heal", CurrentOrder.OrderType == "lead", CurrentOrder.MaxSeparation, null, 150, !BotUsesWitchAvoidance()))
			return;
	}

	// BotIsInPause can call BotFinalizeCurrentOrder, so CurrentOrder can also be null here. Let's check it again...
	if (!CurrentOrder)
		return;

	if (!MovePos || MoveType != AI_MOVE_TYPE.Order)
	{
		// We also get here when we were already executing the order but an higher priority MOVE took over and now it's finished
		BotInitializeCurrentOrder();
	}
	else
	{
		// Already moving for the current order

		// Lets see if we reached the order's destination...
		local destPos = CurrentOrder.DestPos;
		if (!destPos && CurrentOrder.DestEnt)
			destPos = CurrentOrder.DestEnt.GetOrigin();
		if (!destPos)
			destPos = MovePos;

		if ((Origin - destPos).Length() <= CurrentOrder.DestRadius || L4B.IsBotReachOrderPosition(self, CurrentOrder))
		{
			// Yes, we did
			// BotReset(); // No longer needed if we set sb_debug_apoproach_wait_time to something like 0.5 or even 0

			BotFinalizeCurrentOrder();
		}
		else
		{
			// Not yet. Keep moving...
			if (destPos)
			{
				if (L4B.Settings.moveto_nav && (CurrentOrder.OrderType == "scavenge" || CurrentOrder.OrderType == "carry"))
					BotMoveToNav(destPos);
				else
					BotMoveTo(destPos);
			}
			else
				BotFinalizeCurrentOrder();
		}
	}
}

// Handles the bot's open/close door logics
::Left4Bots.AIFuncs.BotThink_Door <- function ()
{
	if (MoveType > AI_MOVE_TYPE.Door)
		return; // Do nothing if there is an ongoing MOVE with higher priority

	if (!DoorEnt)
		return; // Nothing to do

	// Is our door still valid?
	if (!DoorEnt.IsValid())
	{
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - DoorEnt is no longer valid");

		// Nope, reset
		DoorEnt = null;
		DoorZ = 0;
		DoorAct = AI_DOOR_ACTION.None;

		if (MoveType == AI_MOVE_TYPE.Door)
			BotMoveReset();

		return;
	}

	// We do have a door to open/close
	local doorPos = Vector(DoorEnt.GetCenter().x, DoorEnt.GetCenter().y, DoorZ);

	if (DoorAct == AI_DOOR_ACTION.Saferoom)
	{
		// This means that we need to close a saferoom door and we must do it without locking ourselves out

		local area = self.GetLastKnownArea(); // Get the area currently occupied by the bot
		if (area)
		{
			if (area.HasSpawnAttributes(NAVAREA_SPAWNATTR_CHECKPOINT))
			{
				// When the SaferoomDoor gets set, the bot is likely on a nav area with both CHECKPOINT and DOOR spawn attrs
				// Closing the door now can result in the bot locking himself out, so we wait for the bot to step on the first CHECKPOINT nav area without the DOOR attr
				//if (!area.HasSpawnAttributes(NAVAREA_SPAWNATTR_DOOR))
				// Nope, different method: we wait till the bot's distance from the door is > close_saferoom_door_distance
				if ((Origin - doorPos).Length() > L4B.Settings.close_saferoom_door_distance)
				{
					// Now we can finally close it
					DoorAct = AI_DOOR_ACTION.Close;
				}
			}
			else
			{
				// Did the bot step outside the saferoom?
				DoorEnt = null;
				DoorZ = 0;
				DoorAct = AI_DOOR_ACTION.None;

				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - DoorEnt reset; bot stepped outside the saferoom");
			}
		}
	}

	if (DoorAct != AI_DOOR_ACTION.Open && DoorAct != AI_DOOR_ACTION.Close)
		return; // Likely it's still AI_DOOR_ACTION.Saferoom, we must wait until we can actually close it

	// Are we close enough to the door, yet?
	if ((Origin - doorPos).Length() <= L4B.Settings.move_end_radius_door || L4B.CanUseTo(self, DoorEnt))
	{
		// Yes, open/close it

		if (DoorAct == AI_DOOR_ACTION.Open)
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Opening the door: " + DoorEnt.GetName());
		else
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Closing the door: " + DoorEnt.GetName());

		L4B.PlayerPressButton(self, BUTTON_USE, 0.0, DoorEnt, 0, 0, true);
		Left4Timers.AddTimer(null, L4B.Settings.door_failsafe_delay, @(params) ::Left4Bots.DoorFailsafe.bindenv(::Left4Bots)(params.bot, params.door, params.action), { bot = self, door = DoorEnt, action = DoorAct });

		// Reset
		DoorEnt = null;
		DoorZ = 0;
		DoorAct = AI_DOOR_ACTION.None;

		if (MoveType == AI_MOVE_TYPE.Door)
			BotMoveReset();
	}
	else
	{
		// Not yet. Do we need to start or keep moving?
		if (!MovePos || MoveType != AI_MOVE_TYPE.Door)
		{
			MoveType = AI_MOVE_TYPE.Door;
			BotMoveTo(doorPos, true); // Start move
		}
		else
			BotMoveTo(doorPos); // Keep move
	}
}

// Handles other bot's logics
::Left4Bots.AIFuncs.BotThink_Misc <- function ()
{
	if (!L4B.FinalVehicleArrived && L4B.Settings.tank_retreat_radius > 0)
	{
		//local nearestTank = L4B.GetNearestAggroedTankWithin(Origin, 0, L4B.Settings.tank_retreat_radius);
		local nearestTank = L4B.GetNearestAggroedVisibleTankWithin(self, Origin, 0, L4B.Settings.tank_retreat_radius);
		if (nearestTank)
			Left4Utils.BotCmdRetreat(self, nearestTank);
	}

	// Handling car alarms
	if (L4B.Settings.trigger_caralarm)
	{
		local groundEnt = NetProps.GetPropEntity(self, "m_hGroundEntity");
		if (groundEnt && groundEnt.IsValid() && groundEnt.GetClassname() == "prop_car_alarm")
			L4B.TriggerCarAlarm(self, groundEnt);
	}

	//lxc lock func
	BotLockShoot();

	// Paused == 0 or the vanilla AI would be moving the bot while we force the medkit on it (weapon switch fight)
	if (Paused == 0 && self.IsOnThirdStrike() && Left4Utils.HasMedkit(self) && !NetProps.GetPropInt(self, "m_hasVisibleThreats") && !Left4Bots.HasAngryCommonsWithin(Origin, 1, 400, 100) && !Left4Bots.SurvivorsHeldOrIncapped() && !Left4Bots.HasVisibleSpecialInfectedWithin(self, Origin, 400) && !Left4Bots.HasTanksWithin(Origin, 800) && !Left4Bots.HasWitchesWithin(Origin, 300, 100) && (GetCurrentFlowPercentForPlayer(self) < 90 || (Left4Bots.IsSurvivorInCheckpoint(self) && Left4Bots.Settings.new_chapter_min_health == 0)))
	{
		// The first aid kit is the only real healing for a black and white bot, so it takes priority over
		// temporary health: cancel pills/adrenaline orders that would take the medkit's place
		BotCancelAutoOrders("tempheal");

		local holding = self.GetActiveWeapon();
		local holdingKit = holding && holding.IsValid() && holding.GetClassname() == "weapon_first_aid_kit";
		if (!holdingKit)
		{
			// The vanilla AI might be holding pills/adrenaline (or a gun) instead: switch back to the kit and
			// deploy it as soon as the switch is done instead of waiting for the next Misc think cycle
			self.SwitchToItem("weapon_first_aid_kit");
			Left4Timers.AddTimer(null, 0.6, ::Left4Bots.ExtraMedkitBotHeal.bindenv(::Left4Bots), { bot = self });
		}
		else
		{
			Left4Timers.AddTimer(null, 0.2, ::Left4Bots.ExtraMedkitBotHeal.bindenv(::Left4Bots), { bot = self });
		}
	}
	else if (Left4Bots.Settings.heal_auto_use_extra_medkits_enabled && (self.GetHealth() < 40 || (Left4Bots.Bots.len() >= Left4Bots.Survivors.len() && self.GetHealth() < 80 && (Left4Bots.BaseModeName == "coop" || Left4Bots.BaseModeName == "versus" || Left4Bots.BaseModeName == "realism"))))
	{
		local availableMedkits = 0;
		local requiredMedkits = 1;
		local teamDefibs = 0;

		local item = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_MEDKIT);
		if (!item || item.GetClassname() != "weapon_first_aid_kit")
			requiredMedkits++;

		if (item && item.GetClassname() == "weapon_defibrillator")
			teamDefibs++;

		foreach (surv in Left4Bots.GetOtherAliveSurvivors(self.GetPlayerUserId()))
		{
			local holding = surv.GetActiveWeapon();
			if ((holding && holding.IsValid() && holding.GetClassname() == "weapon_first_aid_kit") || !::Left4Utils.HasMedkit(surv) || surv.GetHealth() < self.GetHealth() || (!IsPlayerABot(surv) && surv.GetHealth() < 40))
				requiredMedkits++;

			local survitem = Left4Utils.GetInventoryItemInSlot(surv, INV_SLOT_MEDKIT);
			if (survitem && survitem.GetClassname() == "weapon_defibrillator")
				teamDefibs++;
		}

		local defibsToKeep = teamDefibs < Left4Bots.Settings.team_min_defibs ? teamDefibs : Left4Bots.Settings.team_min_defibs;
		requiredMedkits -= defibsToKeep;

		local ent = null;
		local medkit = null;
		while (ent = Entities.FindByClassnameWithin(ent, "weapon_first_aid_kit*", self.GetOrigin(), 500))
		{
			if (Left4Bots.IsValidPickup(ent) && !(ent.GetEntityIndex() in PickupSkip))
			{
				availableMedkits++;
				medkit = ent;
			}
		}
		if (medkit && availableMedkits >= requiredMedkits && !NetProps.GetPropInt(self, "m_hasVisibleThreats") && (Left4Bots.CanTraceToPickup(self, medkit) || Left4Bots.IsSurvivorInCheckpoint(self)) && !Left4Bots.HasAngryCommonsWithin(Origin, 1, 400, 100) && !Left4Bots.SurvivorsHeldOrIncapped() && !Left4Bots.HasVisibleSpecialInfectedWithin(self, Origin, 400) && !Left4Bots.HasTanksWithin(Origin, 800) && !Left4Bots.HasWitchesWithin(Origin, 300, 100) && (GetCurrentFlowPercentForPlayer(self) < 90 || (Left4Bots.IsSurvivorInCheckpoint(self) && Left4Bots.Settings.new_chapter_min_health == 0)))
		{
			if (item && item.GetClassname() == "weapon_first_aid_kit")
			{
				local holding = self.GetActiveWeapon();
				local holdingKit = holding && holding.IsValid() && holding.GetClassname() == "weapon_first_aid_kit";
				if (!holdingKit)
				{
					self.SwitchToItem("weapon_first_aid_kit");
				}
				else
				{
					Left4Timers.AddTimer(null, 0.2, ::Left4Bots.ExtraMedkitBotHeal.bindenv(::Left4Bots), { bot = self, medkit = medkit });
				}
			}
			else
			{
				// Go and get it. This is a pick-up MOVE like BotThink_Pickup's, so it goes through the same helper:
				// issuing our own MOVE here at every Misc think used to steal the MOVE of the item the pick-up logic
				// was already chasing (and the one of a defib run, since it didn't check the MOVE priority), the two
				// MOVES then alternating every few ticks with the bot stuck between them
				BotPickupMoveTo(medkit, Left4Bots.Bots.len() >= Left4Bots.Survivors.len() ? AI_MOVE_TYPE.PickupHigh : AI_MOVE_TYPE.Pickup, "extra medkit");
			}
		}
	}

	local item = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_MEDKIT);
	if (item)
	{
		local itemClass = item.GetClassname();
		if ((itemClass == "weapon_upgradepack_incendiary" || itemClass == "weapon_upgradepack_explosive") && !Left4Bots.BotShouldStartPause(self, UserId, Origin, SM_IsStuck, false, false, 0))
		{
			self.SwitchToItem(itemClass);
			Left4Timers.AddTimer(null, 0.1, @(params) ::Left4Bots.DoDeployUpgrade.bindenv(::Left4Bots)(params.player), { player = self });
		}
	}

	if (Left4Bots.Settings.dodge_inferno)
	{
		local inferno = null;
		while (inferno = Entities.FindByClassnameWithin(inferno, "inferno", self.GetOrigin(), Left4Bots.Settings.dodge_inferno_radius))
		{
			if (inferno.IsValid())
			{
				local hasBlocker = false;
				for (local child = inferno.FirstMoveChild(); child != null; child = child.NextMovePeer())
				{
					if (child.GetClassname() == "script_nav_blocker")
					{
						hasBlocker = true;
						break;
					}
				}

				if (hasBlocker)
					continue;

				foreach (bot in ::Left4Bots.Bots)
				{
					if (bot.IsValid() && !Left4Bots.SurvivorCantMove(bot, bot.GetScriptScope().Waiting))
						Left4Bots.TryDodgeInferno(bot, inferno);
				}
				local kvs = { classname = "script_nav_blocker", origin = inferno.GetOrigin(), extent = Vector(Left4Bots.Settings.dodge_inferno_radius, Left4Bots.Settings.dodge_inferno_radius, Left4Bots.Settings.dodge_inferno_radius), teamToBlock = "2", affectsFlow = "0" };
				local ent = g_ModeScript.CreateSingleSimpleEntityFromTable(kvs);
				ent.ValidateScriptScope();

				DoEntFire("!self", "SetParent", "!activator", 0, inferno, ent); // parent the nav blocker to the inferno entity so it is automatically killed when the inferno is gone
				DoEntFire("!self", "BlockNav", "", 0, null, ent);
			}
		}
	}

	if (ForcePickup && ForcePickup.IsValid())
	{
		Left4Bots.PickupFailsafe(self, ForcePickup);
	}
	else
	{
		ForcePickup = null;
	}
}

// Handles the bot's enemy melee/shove/shoot logics
// Also prevents the bots for reloading their weapons for no reason while they are executing a MOVE command
::Left4Bots.AIFuncs.BotManualAttack <- function ()
{
	//lxc skip if has higher type
	if (AimType >= AI_AIM_TYPE.Melee)
		return;

	local hasMelee = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_SECONDARY) && Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_SECONDARY).GetClassname() == "weapon_melee";
	local canMelee = ActiveWeapon && ActiveWeapon.GetClassname() == "weapon_melee" && CurTime >= NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack");
											//lxc chainsaw won't set 'IsFiringWeapon()' to true
	local canShove = !self.IsFiringWeapon() && ActiveWeaponId != Left4Utils.WeaponId.weapon_chainsaw && CurTime >= NetProps.GetPropFloat(self, "m_flNextShoveTime"); // TODO: add shove penalty?
	local target = null;
	local dot = 0;
	if (canMelee || canShove)
	{
		// Search for a close target that is in range for both melee and shove
		if (L4B.Settings.shove_tonguevictim_radius > 0)
			target = L4B.GetTongueVictimToShove(self, Origin); // Is there any tongue victim teammate to shove?

		if (!target && L4B.Settings.shove_specials_radius > 0)
			target = L4B.GetSpecialInfectedToShove(self, Origin); // No. Any special infected?

		if (!target && L4B.Settings.shove_commons_radius > 0)
			target = Left4Utils.GetFirstShovableCommonInfectedWithin(self, L4B.Settings.shove_commons_radius); // No. Any common?

		if (target)
		{
			local toTarget = target.GetOrigin() - Origin;
			toTarget.Norm();
			dot = self.EyeAngles().Forward().Dot(toTarget);
		}
	}

	if (ActiveWeapon && (ActiveWeaponSlot == 0 || ActiveWeaponSlot == 1) && (ActiveWeapon.Clip1() == 0 || ActiveWeapon.GetClassname().find("shotgun")))
	{
		Left4Utils.PlayerEnableButton(self, BUTTON_RELOAD);
		Left4Utils.PlayerForceButton(self, BUTTON_RELOAD);
	}

	// If we have a close target that we can either melee or shove then melee/shove it
	if (target && canMelee && dot >= L4B.Settings.manual_attack_mindot)
	{
		//lxc
		BotSetAim(AI_AIM_TYPE.Melee, L4B.GetHitPos(target), 0.01);
		L4B.PlayerPressButton(self, BUTTON_ATTACK);
	}
	else if (target && canShove) // TODO: add dot?
	{
		//lxc z_gun_swing_duration: 0.2 ** How long shove attack is active (can shove an entities)
		BotSetAim(AI_AIM_TYPE.Shove, L4B.GetHitPos(target), 0.01);
		L4B.PlayerPressButton(self, BUTTON_SHOVE);
	}												// depending on manual_attack_mindot, the desired FOV might be larger than the m_hasVisibleThreats FOV, so this condition has to be removed (thx MutinCholer)
	else if (((MovePos && Paused == 0) || L4B.Settings.manual_attack_always) /*&& NetProps.GetPropInt(self, "m_hasVisibleThreats")*/) // m_hasVisibleThreats indicates that a threat is in the bot's current field of view. An infected behind the bot won't set this
	{
		// If no close target or we cannot melee or shove it at the moment, then handle manual shooting to targets in our field of view
		if (ActiveWeapon && (ActiveWeaponSlot == 0 || ActiveWeaponSlot == 1) && !NetProps.GetPropInt(ActiveWeapon, "m_bInReload"))
		{
			if (ActiveWeaponSlot == 1 && Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PRIMARY) && Left4Utils.GetAmmoPercent(Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PRIMARY)) > 0 && !self.IsFiringWeapon() && !(hasMelee && CurTime < NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack")))
				self.SwitchToItem(Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PRIMARY).GetClassname());
			// This check fixes weapon can't fire when holding the ATTACK btton during deploy, any reason for switching weapons may cause it.
			if (self.IsFiringWeapon() || CurTime >= NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack"))
			{
				local tgt = L4B.FindBotNearestEnemy(self, Origin, L4B.GetWeaponRangeById(ActiveWeaponId), L4B.Settings.manual_attack_mindot);
				if (tgt)
				{
					// grenade launcher may fly overhead, so aim the foot
					if (ActiveWeaponId == Left4Utils.WeaponId.weapon_grenade_launcher)
						tgt.head = null;
					BotSetAim(AI_AIM_TYPE.Shoot, tgt.ent, 0.01, 0, 0, tgt.head); //need refresh target next time
					Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
					Left4Utils.PlayerUnForceButton(self, BUTTON_RELOAD);
				}
				// Bots always reload for no reason while executing a MOVE command. Don't let them if there are visible threats and still rounds in the magazine
				if (tgt && ActiveWeapon.Clip1() > 0)
				{
					Left4Utils.PlayerDisableButton(self, BUTTON_RELOAD);
					return;
				}
				else if (!tgt && ActiveWeapon.GetMaxClip1() != 0 && ActiveWeapon.Clip1().tofloat() / ActiveWeapon.GetMaxClip1().tofloat() < 0.6)
				{
					Left4Utils.PlayerEnableButton(self, BUTTON_RELOAD);
					Left4Utils.PlayerForceButton(self, BUTTON_RELOAD);
				}
			}
		}
	}

	Left4Utils.PlayerEnableButton(self, BUTTON_RELOAD);
}

// Based on the Valve's C++ ILocomotion::StuckMonitor()
// It tries to detect the stuck status of the bot before the C++ does. The bot's AI will use this to try to reset the MOVE and start a Pause before the bot gets teleported
::Left4Bots.AIFuncs.BotStuckMonitor <- function ()
{
	if ((NetProps.GetPropInt(self, "m_nButtons") & (BUTTON_FORWARD + BUTTON_BACK + BUTTON_MOVELEFT + BUTTON_MOVERIGHT)) != 0)
	{
		// Bot is trying to move
		if (SM_MoveTime == 0)
			SM_MoveTime = CurTime; // Start of the move
	}
	else
		SM_MoveTime = 0; // No longer trying to move

	if (SM_MoveTime == 0 || (CurTime - SM_MoveTime) < 0.25)
	{
		if (L4B.Settings.stuck_nomove_unstuck && SM_IsStuck)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " [UN-STUCK]");
			if (L4B.Settings.stuck_debug)
				Say(self, "[UN-STUCK]", false);

			SM_IsStuck = false;
		}

		SM_StuckPos = Origin;
		SM_StuckTime = CurTime;

		return false;
	}

	if (SM_IsStuck)
	{
		if ((Origin - SM_StuckPos).Length() > L4B.Settings.stuck_range)
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " [UN-STUCK]");
			if (L4B.Settings.stuck_debug)
				Say(self, "[UN-STUCK]", false);

			SM_IsStuck = false;
			SM_StuckPos = Origin;
			SM_StuckTime = CurTime;
		}
	}
	else
	{
		//if ( /*IsClimbingOrJumping() || */GetBot()->IsRangeGreaterThan( m_stuckPos, STUCK_RADIUS ) )
		if ((Origin - SM_StuckPos).Length() > L4B.Settings.stuck_range)
		{
			SM_StuckPos = Origin;
			SM_StuckTime = CurTime;
		}
		else
		{
			local m_StuckLast = NetProps.GetPropInt(self, "m_StuckLast");
			if (m_StuckLast != 0)
				printl(self.GetPlayerName() + " m_StuckLast: " + m_StuckLast);

			//local minMoveSpeed = 0.1 * GetDesiredSpeed() + 0.1;
			//local escapeTime = L4B.Settings.stuck_range / minMoveSpeed;
			//if ((CurTime - SM_StuckTime) > escapeTime)
			if ((CurTime - SM_StuckTime) >= L4B.Settings.stuck_time)
			{
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " [STUCK]");
				if (L4B.Settings.stuck_debug)
					Say(self, "[STUCK]", false);

				SM_IsStuck = true;

				//if (MovePos)
				//	BotReset();
				//  BotCancelAll();
			}
		}
	}

	return SM_IsStuck;
}

// Override vanilla movement only when the bot is inside or headed into a Witch's safety zone.
::Left4Bots.AIFuncs.BotThink_WitchVanilla <- function ()
{
	local state = WitchVanilla;
	local wasHoldYield = state.kind && "holdYield" in state && state.holdYield;
	// Don't compete with scripted MOVEs, explicit holds, or time-critical team rescues.
	local idle = MoveType == AI_MOVE_TYPE.None || (MoveType == AI_MOVE_TYPE.Order && Paused != 0);
	if (!idle || Waiting || !CanReset || !L4B.WitchAvoidance.IsEnabled() || !L4B.Witches.len() ||
		((state.kind || CurTime >= state.nextCheck) && L4B.SurvivorsHeldOrIncapped()))
	{
		if (state.kind && CanReset && !wasHoldYield)
			BotReset();
		else if (idle)
		{
			L4B.WitchAvoidance.ReleasePass(self);
			if (CanReset)
				state.kind = null;
		}
		return;
	}

	local planner = L4B.WitchAvoidance;
	local checkedRoute = CurTime >= state.nextCheck || (state.kind && planner.BlockerIsStartled(state)) ||
		(planner.IsHolding(state) && planner.InsideLiveCylinder(Origin)) ||
		(state.kind == "detour" && !state.blocked && (Origin - state.point).Length() <= planner.BypassArrival);
	if (checkedRoute)
	{
		state.nextCheck = CurTime + planner.VanillaRecheckTime;
		local tracked = state.kind && state.blocker && "ent" in state.blocker ? state.blocker.ent : null;
		local dangers = planner.Observe(self, Origin, CurTime, WitchSightings, null, tracked);
		local wasYielding = "combatYield" in state && state.combatYield;
		if (wasYielding)
		{
			if (planner.ShouldYieldHold(self, Origin, dangers))
				return; // Don't reacquire the hold each think while vanilla handles the threat.
			state.combatYield = false;
		}
		local velocity = self.GetVelocity();
		if (state.kind == "probe")
		{
			local probe = planner.ContinueFollowProbe(self, Origin, velocity, state, dangers, CurTime);
			if (probe)
			{
				planner.UpdatePass(self, Origin, probe, dangers, CurTime);
				planner.DrawFollowProbe(Origin);
				return;
			}
			state.noRouteSince <- null;
			if (!planner.InsideCylinder(Origin, dangers))
			{
				planner.UpdatePass(self, Origin, null, dangers, CurTime);
				if (state.probe.entered || !planner.CurrentBlocker(state.blocker, dangers))
				{
					state.kind = null; // Cleared the cylinder (or the Witch became irrelevant).
					return;
				}
				state.kind = "hold";
				state.point = Origin;
				state.retryAt <- CurTime;
			}
		}
		local stalled = false, endedLeg = false;
		local holding = planner.IsHolding(state);
		local blocker = state.kind ? planner.CurrentBlocker(state.blocker, dangers) : null;
		local movingBlocker = state.kind && planner.BlockerHasMotion(state.blocker, blocker);
		local laneOpened = holding && "blockerClosed" in state && state.blockerClosed && (!blocker || !blocker.closed);
		local retry = laneOpened || state.kind != "hold" || CurTime >= state.retryAt;
		if (state.kind == "detour")
		{
			local distance = (Origin - state.route[state.next]).Length();
			if (distance < state.progressDistance - 6)
			{
				state.progressDistance = distance;
				state.progressAt = CurTime;
			}
			// CommandABot doesn't expose the live MOVE state. Arrival or the existing
			// lack-of-progress timeout is our indication that this leg may be done.
			stalled = !state.blocked && CurTime - state.progressAt >= 1.4;
			endedLeg = !state.blocked && (distance <= planner.BypassArrival || stalled);
			retry = laneOpened || stalled || (state.blocked && CurTime - state.blockedAt >= 0.4);
		}
		local intent = null;
		if (dangers.len())
		{
			local rejoin = null;
			local recheckMoving = movingBlocker && CurTime >= state.nextIntentCheck;
			if ((endedLeg || recheckMoving) && !planner.InsideCylinder(Origin, dangers))
			{
				rejoin = planner.RecoverFollowIntent(Origin, L4B.GetOtherAliveHumanSurvivors(UserId), state.followTarget, dangers);
				if (recheckMoving)
					state.nextIntentCheck = CurTime + 0.35;
				if ((recheckMoving && rejoin && !rejoin.partial && !planner.RouteConflict(rejoin.route, dangers)) ||
					(endedLeg && planner.CanResumeFollow(Origin, rejoin, state.blocker, dangers)))
				{
					planner.DrawFollowTarget(rejoin.target);
					BotReset(); // No more waypoint MOVEs; keep walking near the cylinder.
					planner.ApplyWalkPace(self, Origin, null, dangers, CurTime);
					return;
				}
			}
			if (!state.kind)
			{
				local humans = L4B.GetOtherAliveHumanSurvivors(UserId);
				if (wasYielding && "followTarget" in state && state.followTarget)
					intent = planner.RecoverFollowIntent(Origin, humans, state.followTarget);
				else
					intent = planner.FollowIntent(Origin, velocity, humans);
			}
			else if (rejoin && "exitOnly" in state && state.exitOnly)
				intent = rejoin;
			else if ((holding || stalled) && (retry || CurTime >= state.nextIntentCheck))
			{
				intent = rejoin ? rejoin : planner.RecoverFollowIntent(Origin, L4B.GetOtherAliveHumanSurvivors(UserId), state.followTarget, dangers);
				state.nextIntentCheck = CurTime + 0.35;
			}
		}
		local plan = planner.PlanVanilla(Origin, velocity, dangers, state, self, retry, intent, stalled);
		local startingHold = planner.IsHolding(plan) && !planner.IsHolding(state);
		local startingDetour = !state.kind && plan && plan.kind == "detour";
		if ((startingHold || startingDetour) && !planner.InsideCylinder(Origin, dangers))
		{
			// The heading-based guess can miss a closer human behind the bot. Check
			// for a clear approach before starting either a hold or a forced bypass.
			local preferred = intent ? intent.target : (state.kind ? state.followTarget : null);
			local follow = planner.RecoverFollowIntent(Origin, L4B.GetOtherAliveHumanSurvivors(UserId), preferred, dangers);
			if (startingHold ? follow && !planner.RouteConflict(follow.route, dangers) :
				planner.CanResumeFollow(Origin, follow, plan.blocker, dangers))
			{
				intent = follow;
				plan = null;
			}
		}
		local holdingNow = planner.IsHolding(plan);
		if (holdingNow && !wasYielding && planner.ShouldYieldHold(self, Origin, dangers))
		{
			if (state.kind && !wasHoldYield)
				BotReset();
			else
			{
				state.kind = null;
				planner.ReleasePass(self);
			}
			state.combatYield <- true;
			return;
		}
		plan = planner.TryFollowProbe(self, Origin, velocity, plan, state, dangers, CurTime);
		if (plan && plan.kind == "probe")
		{
			if (state.kind && !wasHoldYield)
			{
				Left4Utils.BotCmdReset(self);
				DelayedReset = false;
			}
			planner.UpdatePass(self, Origin, plan, dangers, CurTime);
			state.kind = "probe";
			state.probe <- plan.probe;
			state.blocker <- plan.blocker;
			state.holdYield <- true; // Native movement owns this window, not a MOVE.
			planner.DrawFollowProbe(Origin);
			return;
		}
		local holdPoint = holdingNow ? planner.HoldPoint(self, Origin, dangers) : null;
		local holdYield = holdingNow && !holdPoint;
		planner.UpdatePass(self, Origin, holdYield ? null : plan, dangers, CurTime);
		if (intent)
			planner.DrawFollowTarget(intent.target);
		if (!plan)
		{
			if (state.kind && !wasHoldYield)
			{
				BotReset();
				planner.ApplyWalkPace(self, Origin, null, dangers, CurTime);
			}
			else
				state.kind = null;
			return;
		}

		if (state.kind != plan.kind)
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Vanilla Witch route: " + plan.kind);
		local blocked = "blocked" in plan && plan.blocked;
		local wasBlocked = state.kind == "detour" && state.blocked;
		local point = holdPoint ? holdPoint : plan.point;
		if (holdYield)
		{
			if (state.kind && !wasHoldYield)
			{
				// Release the engine MOVE once, but keep checking for a valid crossing.
				Left4Utils.BotCmdReset(self);
				DelayedReset = false;
			}
			state.movePending <- false;
		}
		else if (wasHoldYield || state.kind != plan.kind || blocked != wasBlocked || (point - state.point).Length() > 5 ||
			(plan.kind == "detour" && (state.next != plan.next || stalled)))
			state.movePending <- true;
		state.holdYield <- holdYield;
		if (blocked && !wasBlocked)
			state.blockedAt <- CurTime;
		if (plan.kind == "detour" && (state.kind != "detour" || state.route != plan.route || state.next != plan.next || (wasBlocked && !blocked) || stalled))
		{
			state.progressAt <- CurTime;
			state.progressDistance <- (Origin - plan.route[plan.next]).Length();
		}
		state.point = point;
		if (!state.kind)
			state.nextIntentCheck <- CurTime;
		if (!state.kind || intent)
			state.followTarget <- intent ? intent.target : null;
		else
			planner.DrawFollowTarget(state.followTarget);
		if (retry && plan.kind == "hold")
			state.retryAt <- CurTime + planner.VanillaHoldRetry;
		state.kind = plan.kind;
		state.noRouteSince <- "noRouteSince" in plan ? plan.noRouteSince : null;
		state.heading = plan.heading;
		state.blocker <- plan.blocker;
		state.blockerClosed <- plan.blocker && "closed" in plan.blocker && plan.blocker.closed;
		state.route <- "route" in plan ? plan.route : null;
		state.next <- "next" in plan ? plan.next : 0;
		state.bypassGoal <- "bypassGoal" in plan ? plan.bypassGoal : null;
		state.tail <- "tail" in plan ? plan.tail : null;
		state.exitOnly <- "exitOnly" in plan && plan.exitOnly;
		state.blocked <- blocked;
	}

	if (state.kind && !("holdYield" in state && state.holdYield))
	{
		local holding = planner.IsHolding(state);
		local sendMove = state.movePending || (holding && CurTime >= state.nextMove);
		if (sendMove)
		{
			if (holding && !checkedRoute)
			{
				local live = planner.LocalLiveCylinders(Origin, null, WitchSightings);
				local point = planner.HoldPoint(self, Origin, live);
				if (!point)
				{
					Left4Utils.BotCmdReset(self);
					planner.UpdatePass(self, Origin, null, live, CurTime);
					state.holdYield <- true;
					state.movePending = false;
					DelayedReset = false;
					return;
				}
				state.point = point;
			}
			Left4Utils.BotCmdMove(self, state.point);
			state.movePending = false;
			state.nextMove = CurTime + 0.12; // Only used to refresh a stationary hold.
			DelayedReset = false;
			if (L4B.Settings.moveto_debug_duration > 0)
				DebugDrawCircle(state.point, Vector(255, 180, 0), 255, 6, true, L4B.Settings.moveto_debug_duration);
		}
		if (checkedRoute || sendMove)
		{
			planner.DrawForcedMove(Origin, state.point, holding ? "hold" : state.kind);
			planner.DrawBypass(state);
		}
	}
}

// True for scripted travel only; vanilla has no exposed destination and uses its own lookahead.
::Left4Bots.AIFuncs.BotUsesWitchAvoidance <- function ()
{
	return L4B.WitchAvoidance.IsEnabled() && CurrentOrder &&
		(CurrentOrder.DestPos || CurrentOrder.DestEnt || CurrentOrder.OrderType == "lead");
}

::Left4Bots.AIFuncs.BotPlanWitchMove <- function (goal)
{
	local planner = L4B.WitchAvoidance;
	local previous = WitchMovePlan;
	local sameOrder = previous && (previous.order == CurrentOrder ||
		(previous.kind == "detour" && planner.HasInsidePass(self, Origin, CurTime)));
	local goalChanged = !sameOrder || (goal - previous.goal).Length() > 36;
	local ignored = CurrentOrder && CurrentOrder.OrderType == "witch" ? CurrentOrder.DestEnt : null;
	local tracked = sameOrder && "blocker" in previous && previous.blocker && "ent" in previous.blocker ? previous.blocker.ent : null;
	local blockerMoved = tracked && tracked.IsValid() && planner.BlockerMoved(previous.blocker, tracked.GetOrigin());
	if (!goalChanged && CurTime < previous.nextCheck && !planner.BlockerIsStartled(previous) && !blockerMoved &&
		(!planner.IsHolding(previous) || !planner.InsideLiveCylinder(Origin, ignored)) &&
		(previous.kind != "detour" || (Origin - previous.point).Length() > planner.WaypointRadius))
	{
		// The route cache must not also cache the bot's stationary move target.
		if (planner.IsHolding(previous) && !previous.combatYield)
		{
			local live = planner.LocalLiveCylinders(Origin, ignored, WitchSightings);
			previous.holdPoint = planner.HoldPoint(self, Origin, live);
			previous.holdYield = !previous.holdPoint;
			planner.ApplyWalkPace(self, Origin, previous.holdYield ? null : previous, live, CurTime);
		}
		return previous;
	}
	local dangers = planner.Observe(self, Origin, CurTime, WitchSightings, ignored, tracked);
	local wasYielding = sameOrder && previous.combatYield;
	local committed = sameOrder && !wasYielding && previous.kind == "detour" ? previous.point : null;
	local distance = committed ? (Origin - committed).Length() : 0;
	local progressed = committed && distance < previous.progressDistance - 6;
	local stalled = committed && !progressed && CurTime - previous.progressAt >= 1.4;
	local plan = sameOrder && previous.kind == "probe" ? planner.ContinueFollowProbe(self, Origin, self.GetVelocity(), previous, dangers, CurTime) : null;
	if (!plan)
	{
		plan = planner.Plan(Origin, goal, dangers, goalChanged, sameOrder && !wasYielding ? previous : null, self, stalled);
		plan = planner.TryFollowProbe(self, Origin, self.GetVelocity(), plan, sameOrder ? previous : null, dangers, CurTime);
	}
	plan.retryInside <- stalled && plan.kind == "detour" && planner.InsideCylinder(Origin, dangers);
	if (plan.kind == "detour")
	{
		local restart = !committed || (plan.point - committed).Length() > 5 || plan.retryInside;
		plan.progressAt <- restart || progressed ? CurTime : previous.progressAt;
		plan.progressDistance <- restart || progressed ? (Origin - plan.point).Length() : previous.progressDistance;
	}
	local holding = planner.IsHolding(plan);
	plan.combatYield <- (holding || wasYielding) && planner.ShouldYieldHold(self, Origin, dangers);
	plan.holdPoint <- holding && !plan.combatYield ? planner.HoldPoint(self, Origin, dangers) : null;
	plan.holdYield <- holding && !plan.holdPoint;
	planner.UpdatePass(self, Origin, plan.combatYield || plan.holdYield ? null : plan, plan.combatYield ? [] : dangers, CurTime);
	plan.order <- CurrentOrder;
	plan.goal <- goal;
	local movingBlocker = "blocker" in plan && plan.blocker && "forecast" in plan.blocker && plan.blocker.forecast;
	plan.nextCheck <- CurTime + (plan.kind == "probe" || movingBlocker ? planner.VanillaRecheckTime :
		(!plan.combatYield && planner.IsHolding(plan) ? planner.VanillaHoldRetry : planner.RecheckTime));
	if (!sameOrder || previous.kind != plan.kind)
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Witch route: " + plan.kind);
	WitchMovePlan = plan;
	return plan;
}

// Keep the requested goal (MovePos) distinct from the point actually sent to the engine (MovePosReal).
// force = true starts/refreshes a MOVE. snapToNav is used for destinations that need nav projection.
::Left4Bots.AIFuncs.BotMoveTo <- function (dest, force = false, snapToNav = false)
{
	if (!dest || (NetProps.GetPropInt(self, "m_fFlags") & (1 << 5)))
		return;

	if (WitchVanilla.kind)
	{
		L4B.WitchAvoidance.ReleasePass(self);
		WitchVanilla.kind = null;
		force = true; // Replace the engine command issued by the vanilla guard.
	}
	local managed = MoveType == AI_MOVE_TYPE.Order && (BotUsesWitchAvoidance() ||
		(WitchMovePlan && L4B.WitchAvoidance.HasInsidePass(self, Origin, CurTime)));
	if (!managed && "WitchMovePlan" in this && WitchMovePlan)
	{
		if (MoveType == AI_MOVE_TYPE.Order && (WitchMovePlan.kind != "direct" || WitchMovePlan.combatYield))
			force = true; // Replace a stale hold/detour even if the order's goal hasn't changed.
		L4B.WitchAvoidance.ReleasePass(self);
		WitchMovePlan = null;
	}
	local realDest = dest, lastPlan = null, plan = null, changedPlan = false, refreshHold = false;
	// Don't project an ordinary, throttled MOVE. A managed MOVE still needs its safety check.
	if (!managed && !force && MovePos && NeedMove <= 0 && ((dest - MovePos).Length() <= 5 || CurTime < NextMoveTime))
		return;

	if (snapToNav)
	{
		// Keep LOS checking here; snapping through a wall can prevent a bot from using a nearby entity.
		local area = NavMesh.GetNearestNavArea(dest, 120, true, false);
		if (area)
		{
			realDest = L4B.WitchAvoidance.PointOnArea(dest, area);
			if (L4B.Settings.moveto_debug_duration > 0 && CurTime >= NextMoveTime)
				area.DebugDrawFilled(0, 0, 255, 255, L4B.Settings.moveto_debug_duration, true);
		}
		else if (force || !MovePos)
			L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " - BotMoveToNav -> " + dest + " - No NavArea found nearby; using the dest pos");
	}

	if (managed)
	{
		lastPlan = WitchMovePlan;
		local wasYielding = lastPlan && (lastPlan.combatYield || lastPlan.holdYield || lastPlan.kind == "yield" || lastPlan.kind == "probe");
		plan = BotPlanWitchMove(realDest);
		if (plan.combatYield || plan.holdYield || plan.kind == "yield" || plan.kind == "probe")
		{
			if (MovePosReal)
			{
				if ((plan.holdYield || plan.kind == "probe") && !plan.combatYield && CanReset)
				{
					Left4Utils.BotCmdReset(self); // Drop the invalid MOVE, not the walk pace near the Witch.
					DelayedReset = false;
				}
				else
					BotReset();
			}
			MovePos = dest; // Preserve the order while not issuing a forced MOVE.
			MovePosReal = null;
			NeedMove = 0;
			if (plan.kind == "probe" && plan != lastPlan)
				L4B.WitchAvoidance.DrawFollowProbe(Origin);
			return;
		}
		if (wasYielding || (plan != lastPlan && plan.retryInside))
			force = true;
		if (plan.kind != "direct")
			realDest = plan.holdPoint ? plan.holdPoint : plan.point;
		changedPlan = lastPlan ?
			(lastPlan.kind != plan.kind || L4B.WitchAvoidance.IsHolding(lastPlan) != L4B.WitchAvoidance.IsHolding(plan) ||
				(plan.kind == "detour" && (plan.point - lastPlan.point).Length() > 5)) : plan.kind != "direct";
		// A MOVE to our feet replaces the previous approach without handing the order to vanilla AI.
		refreshHold = L4B.WitchAvoidance.IsHolding(plan) && (CurTime >= NextMoveTime ||
			(MovePosReal && (realDest - MovePosReal).Length() > 5));
	}

	local detouring = plan && plan.kind == "detour" && !L4B.WitchAvoidance.IsHolding(plan);
	if (detouring && !force && !changedPlan && NeedMove <= 0 && MovePosReal && (realDest - MovePosReal).Length() <= 5)
	{
		MovePos = dest; // A moving order target doesn't invalidate the current waypoint command.
		return;
	}
	if (force || !MovePos || changedPlan || (detouring && MovePosReal && (realDest - MovePosReal).Length() > 5))
		NeedMove = detouring ? 1 : 2; // Keep the legacy second send only for non-detour moves.
	if (!refreshHold && NeedMove <= 0 && ((dest - MovePos).Length() <= 5 || CurTime < NextMoveTime))
		return;

	Waiting = false;
	if (NetProps.GetPropInt(self, "movetype") == 0)
		NetProps.SetPropInt(self, "movetype", 2);
	NetProps.SetPropInt(self, "m_afButtonForced", NetProps.GetPropInt(self, "m_afButtonForced") & (~BUTTON_DUCK));

	MovePos = dest;
	MovePosReal = realDest;
	NextMoveTime = CurTime + 0.5;

	if (L4B.Settings.moveto_debug_duration > 0)
		DebugDrawCircle(MovePosReal, Vector(255, 0, 0), 255, 6, true, L4B.Settings.moveto_debug_duration);

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - MOVE -> " + MovePos + " (real: " + MovePosReal + ")");
	Left4Utils.BotCmdMove(self, MovePosReal);
	if (plan && plan.kind != "direct")
	{
		L4B.WitchAvoidance.DrawForcedMove(Origin, MovePosReal, plan.kind);
		L4B.WitchAvoidance.DrawBypass(plan);
	}
	DelayedReset = false;
	if (NeedMove > 0)
		NeedMove--;
}

::Left4Bots.AIFuncs.BotMoveToNav <- function (dest, force = false)
{
	BotMoveTo(dest, force, true);
}

// Reset the MOVE parameters and, if needed, the MOVE itself and the movetype
::Left4Bots.AIFuncs.BotMoveReset <- function ()
{
	if (MoveType == AI_MOVE_TYPE.Order && "WitchMovePlan" in this && WitchMovePlan && WitchMovePlan.kind == "detour" &&
		L4B.WitchAvoidance.HasInsidePass(self, self.GetOrigin(), Time()))
		return;

	// Reset the MOVE if needed
	if (MovePos)
		BotReset();

	// Reset movetype if needed
	Waiting = false;
	if (NetProps.GetPropInt(self, "movetype") == 0)
		NetProps.SetPropInt(self, "movetype", 2);
	NetProps.SetPropInt(self, "m_afButtonForced", NetProps.GetPropInt(self, "m_afButtonForced") & (~BUTTON_DUCK));

	// Reset MOVE parameters
	if ("WitchMovePlan" in this)
		WitchMovePlan = null;
	MoveEnt = null;
	MovePos = null;
	MovePosReal = null;
	MoveType = AI_MOVE_TYPE.None;
	NeedMove = 0;

	// No MOVE, so the pick-up attempt (if any) is over too
	PickupMoveEnt = null;
	PickupMoveTime = 0;
	PickupMoveDist = -1;
}

// Send a RESET command to the bot (if CanReset is true)
::Left4Bots.AIFuncs.BotReset <- function (isDelayed = false)
{
	if (CanReset)
	{
		if (isDelayed)
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - DELAYED RESET");
		else
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - RESET");

		// TODO: Should we send delayed resets or not? It seems that they can get the bots stuck sometimes. Need to verify
		//if (!isDelayed)
			Left4Utils.BotCmdReset(self);

		L4B.WitchAvoidance.ReleasePass(self);
		WitchVanilla.kind = null;
		DelayedReset = false;
	}
	else
	{
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - RESET has been delayed");

		DelayedReset = true;
	}
}

// Updates the bot's pickups search lists (WeaponsToSearch and UpgradesToSearch)
// "deficits" holds how many weapons of each category (shotguns/snipers/rifles/magnums) the team is still missing,
// as decided by OnInventoryManager. Every time a bot is told to go get one of them the corresponding counter is
// decremented, so that only as many bots as needed go after each missing weapon
::Left4Bots.AIFuncs.BotUpdatePickupToSearch <- function (deficits)
{
	WeaponsToSearch.clear();
	UpgradesToSearch.clear();

	local currWeps = [Left4Utils.WeaponId.none, Left4Utils.WeaponId.none, Left4Utils.WeaponId.none, Left4Utils.WeaponId.none, Left4Utils.WeaponId.none]; // Will be filled with the weapon ids of the bot's current weapons
	local hasT1Shotgun = false;
	local hasT2Shotgun = false;
	local hasT1Sniper = false;
	local hasT2Sniper = false;
	local hasT1Rifle = false;
	local hasT2Rifle = false;
	local hasT3Weapon = false; // https://github.com/smilz0/Left4Bots/issues/70
	local priAmmoPercent = 100;
	local hasAmmoUpgrade = true;
	local hasLaserSight = true;
	local hasChainsaw = false;
	local hasPistol = false;
	local hasDualPistol = false;
	local hasMagnum = false;
	local hasMelee = false;
	local hasMolotov = false;
	local hasPipeBomb = false;
	local hasVomitJar = false;
	local hasMedkit = false;
	local hasDefib = false;
	local hasUpgdInc = false;
	local hasUpgdExp = false;
	local wantsMolotov = false;
	local wantsPipeBomb = false;
	local wantsVomitJar = false;
	local wantsMedkit = false;
	local wantsDefib = false;
	local wantsUpgdInc = false;
	local wantsUpgdExp = false;
	local inv = {};

	GetInvTable(self, inv);

	// For each slot...
	for (local i = 0; i < 5; i++)
	{
		local slot = "slot" + i;
		if (slot in inv)
		{
			// Get the current weapon id for this slot (if any)
			currWeps[i] = Left4Utils.GetWeaponId(inv[slot]);

			switch (i)
			{
				case 0:
					hasT1Shotgun = (currWeps[i] == Left4Utils.WeaponId.weapon_shotgun_chrome) || (currWeps[i] == Left4Utils.WeaponId.weapon_pumpshotgun);
					hasT2Shotgun = (currWeps[i] == Left4Utils.WeaponId.weapon_autoshotgun) || (currWeps[i] == Left4Utils.WeaponId.weapon_shotgun_spas);
					hasT1Sniper = currWeps[i] == Left4Utils.WeaponId.weapon_hunting_rifle;
					hasT2Sniper = (currWeps[i] == Left4Utils.WeaponId.weapon_sniper_military) || (currWeps[i] == Left4Utils.WeaponId.weapon_sniper_scout) || (currWeps[i] == Left4Utils.WeaponId.weapon_sniper_awp);
					hasT1Rifle = currWeps[i] == Left4Utils.WeaponId.weapon_rifle;
					hasT2Rifle = (currWeps[i] == Left4Utils.WeaponId.weapon_rifle_desert) || (currWeps[i] == Left4Utils.WeaponId.weapon_rifle_ak47) || (currWeps[i] == Left4Utils.WeaponId.weapon_rifle_sg552);
					hasT3Weapon = (currWeps[i] == Left4Utils.WeaponId.weapon_grenade_launcher) || (currWeps[i] == Left4Utils.WeaponId.weapon_rifle_m60);
					priAmmoPercent = Left4Utils.GetAmmoPercent(inv[slot]);
					hasAmmoUpgrade = NetProps.GetPropInt(inv[slot], "m_nUpgradedPrimaryAmmoLoaded") >= L4B.Settings.pickups_wep_upgraded_ammo;
					hasLaserSight = (NetProps.GetPropInt(inv[slot], "m_upgradeBitVec") & 4) != 0;

					break;

				case 1:
					hasChainsaw = currWeps[i] == Left4Utils.WeaponId.weapon_chainsaw;
					hasPistol = currWeps[i] == Left4Utils.WeaponId.weapon_pistol;
					if (hasPistol)
						//hasDualPistol = NetProps.GetPropInt(inv[slot], "m_hasDualWeapons") > 0; // ???? This doesn't work sometimes
						hasDualPistol = NetProps.GetPropInt(inv[slot], "m_isDualWielding") > 0;
					hasMagnum = currWeps[i] == Left4Utils.WeaponId.weapon_pistol_magnum;
					hasMelee = currWeps[i] > Left4Utils.MeleeWeaponId.none;

					break;

				case 2:
					hasMolotov = currWeps[i] == Left4Utils.WeaponId.weapon_molotov;
					hasPipeBomb = currWeps[i] == Left4Utils.WeaponId.weapon_pipe_bomb;
					hasVomitJar = currWeps[i] == Left4Utils.WeaponId.weapon_vomitjar;

					break;

				case 3:
					hasMedkit = currWeps[i] == Left4Utils.WeaponId.weapon_first_aid_kit;
					hasDefib = currWeps[i] == Left4Utils.WeaponId.weapon_defibrillator;
					hasUpgdInc = currWeps[i] == Left4Utils.WeaponId.weapon_upgradepack_incendiary;
					hasUpgdExp = currWeps[i] == Left4Utils.WeaponId.weapon_upgradepack_explosive;

					break;
			}
		}
	}

	local slotIdx = 0;
	local useWeapon = (slotIdx in UseWeapons) ? UseWeapons[slotIdx] : 0;
	if (L4B.Settings.pickups_wep_always || (MovePos && MoveType == AI_MOVE_TYPE.Order && Paused == 0))
	{
		// PRIMARY
		if (useWeapon != 0 && useWeapon == currWeps[slotIdx])
		{
			// They ordered to pickup a weapon with the "use" order and we already picked that weapon up. No need to look for other weapons
		}
		else
		{
			if (useWeapon != 0)
				WeaponsToSearch[useWeapon] <- 0; // Always add the "use" weapon, if any

			// "needsAmmo" = our primary is below pickups_wep_ammo_replenish (or we have no primary at all).
			// Getting a working weapon matters more than keeping the team composition balanced, so such a bot
			// ignores the team_min_* checks below and goes after any primary category
			local needsAmmo = currWeps[slotIdx] == Left4Utils.WeaponId.none || priAmmoPercent < L4B.Settings.pickups_wep_ammo_replenish;

			// If our current primary weapon is one of the categories the team must keep (shotgun/sniper/rifle), we must keep it
			local keepPrimary = false;
			if (hasT1Shotgun || hasT2Shotgun)
				keepPrimary = L4B.TeamShotguns <= L4B.Settings.team_min_shotguns;
			else if (hasT1Sniper || hasT2Sniper)
				keepPrimary = L4B.TeamSnipers <= L4B.Settings.team_min_snipers;
			else if (hasT1Rifle || hasT2Rifle)
				keepPrimary = L4B.TeamRifles <= L4B.Settings.team_min_rifles;

			// A weapon that is running out of ammo is not worth keeping just because the team composition
			// requires that category, so we go back to following our preferences and any category we may find
			if (keepPrimary && needsAmmo)
				keepPrimary = false;

			if (keepPrimary)
			{
				// We have a shotgun/sniper/rifle but its team count is <= its team_min_* setting, so we need to make sure to keep it. Just upgrade it if needed

				if (hasT1Shotgun)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_autoshotgun] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_shotgun_spas] <- 0;
				}
				else if (hasT1Sniper)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_military] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_scout] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_awp] <- 0;
				}
				else if (hasT1Rifle)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_desert] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_ak47] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_sg552] <- 0;
				}
			}
			else
			{
				// We either don't have a shotgun/sniper/rifle or its team count is > its team_min_* setting, so we can follow our preference and try to get an higher priority weapon

				local stop = false; // If find weapon in the current Tier, stop add weapons.
				foreach (Tier, list in WeapPref[slotIdx])
				{
					if (list.len() < 2) // The list must contain at least two items: [noPref, weapon...]
						continue;

					if (list[0]) // noPref
					{
						// If priority must be ignored, add all the listed weapons for this slot. Order doesn't matter
						if (currWeps[slotIdx] == Left4Utils.WeaponId.none || priAmmoPercent < L4B.Settings.pickups_wep_replace_ammo || list.find(currWeps[slotIdx]) == null) // <- this will also include the first element (noPref) but that boolean won't match an integer with the weapon id so it shouldn't be a problem
						{
							// Start from 1 to skip the noPref element
							for (local x = 1; x < list.len(); x++)
								WeaponsToSearch[list[x]] <- 0;
						}
						else
						{
							stop = true;
						}
					}
					else
					{
						for (local x = 1; x < list.len(); x++)
						{
							// Add all the preference weapons that have higher priority than the one we have in the inventory
							// Or add them all if ammo percent of our primary weapon is < pickups_wep_replace_ammo
							local prefId = list[x];
							if (prefId != currWeps[slotIdx] || priAmmoPercent < L4B.Settings.pickups_wep_replace_ammo)
								WeaponsToSearch[prefId] <- 0;
							else
							{
								stop = true;
								break;
							}
						}
					}

					if (stop)
					{
						break;
					}
				}

				// If we need ammo (see needsAmmo above) we go after every primary category, even the ones the team has
				// enough of: an empty-handed bot is worse than a slightly unbalanced composition. BotGetNearestPickupWithin
				// only accepts the swap if the weapon on the ground holds more ammo than the one we'd drop, so we still
				// never trade our primary for a worse one
				if (needsAmmo)
				{
					foreach (weaponId, category in Left4Bots.WeaponCategories)
						WeaponsToSearch[weaponId] <- 0;
				}

				// But if the team is missing shotguns we must also make sure to try to get one as we currently don't have one.
				// The deficit is assigned to a single bot at a time (deficits.shotguns is decremented) or every bot would go after
				// the same weapon, overshoot team_min_shotguns and then try to get rid of the "surplus", swapping weapons forever
				// (a bot that's after every category for its own ammo needs still consumes the deficit: it's a bot that will
				// indeed pick up a shotgun if it finds one)
				if (deficits.shotguns > 0)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_autoshotgun] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_shotgun_spas] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_pumpshotgun] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_shotgun_chrome] <- 0;
					deficits.shotguns -= 1;
				}

				// Same for snipers and rifles
				if (deficits.snipers > 0)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_hunting_rifle] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_military] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_scout] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_sniper_awp] <- 0;
					deficits.snipers -= 1;
				}

				if (deficits.rifles > 0)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_desert] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_ak47] <- 0;
					WeaponsToSearch[Left4Utils.WeaponId.weapon_rifle_sg552] <- 0;
					deficits.rifles -= 1;
				}
			}
		}

		// If ammo percent < 95 and no laser/ammo upgrade, add the current weapon too so we can get one with full ammo
		if (currWeps[slotIdx] > Left4Utils.WeaponId.none && priAmmoPercent < L4B.Settings.pickups_wep_ammo_replenish && !hasLaserSight && !hasAmmoUpgrade)
		{
			if (currWeps[slotIdx] in Left4Bots.WeaponCategories)
			{
				local weaponCategory = Left4Bots.WeaponCategories[currWeps[slotIdx]];
				foreach (weapon, category in Left4Bots.WeaponCategories)
				{
					if (weaponCategory == category)
						WeaponsToSearch[weapon] <- 0;
				}
			}
			else
			{
				WeaponsToSearch[currWeps[slotIdx]] <- 0;
			}
		}

		// SECONDARY
		slotIdx = 1;
		useWeapon = (slotIdx in UseWeapons) ? UseWeapons[slotIdx] : 0;
		if (useWeapon != 0 && useWeapon == currWeps[slotIdx])
		{
			// They ordered to pickup a weapon with the "use" order and we already picked that weapon up. No need to look for other weapons
		}
		else
		{
			if (useWeapon != 0)
				WeaponsToSearch[useWeapon] <- 0; // Always add the "use" weapon, if any

			if (hasMagnum && L4B.TeamMagnums <= L4B.Settings.team_min_magnums)
			{
				// We have a magnum but TeamMagnums <= team_min_magnums so we need to make sure to keep it (there is no tier2 magnum to upgrade to)
			}
			else
			{
				// We either don't have a magnum or TeamMagnums > team_min_magnums so we can follow our preference and try to get an higher priority weapon

				local stop = false; // If find weapon in the current Tier, stop add weapons.
				foreach (Tier, list in WeapPref[slotIdx])
				{
					if (list.len() < 2) // The list must contain at least two items: [noPref, weapon...]
						continue;

					for (local x = 1; x < list.len(); x++)
					{
						local prefId = list[x];
						if (hasChainsaw && L4B.TeamChainsaws > L4B.Settings.team_max_chainsaws)
						{
							// Try to get rid of chainsaw by replacing with anything else
							if (prefId != Left4Utils.WeaponId.weapon_chainsaw)
							{
								if (prefId > Left4Utils.MeleeWeaponId.none && L4B.TeamMelee >= L4B.Settings.team_max_melee)
								{
									// But always take care of the team_max_chainsaws / team_max_melee limits
								}
								else
									WeaponsToSearch[prefId] <- 0;
							}
						}
						else if (hasMelee && L4B.TeamMelee > L4B.Settings.team_max_melee)
						{
							// Try to get rid of melee by replacing with any non melee secondary
							if (prefId < Left4Utils.MeleeWeaponId.none)
							{
								if (prefId == Left4Utils.WeaponId.weapon_chainsaw && L4B.TeamChainsaws >= L4B.Settings.team_max_chainsaws)
								{
									// But always take care of the team_max_chainsaws / team_max_melee limits
								}
								else
									WeaponsToSearch[prefId] <- 0;
							}
						}
						else
						{
							// If noPref and slot is currently empty, add all the weapons. Order doesn't matter
							// If !noPref add all the preference weapons that have higher priority than the one we have in the inventory
							if (list[0] ? currWeps[slotIdx] == Left4Utils.WeaponId.none || list.find(currWeps[slotIdx]) == null : prefId != currWeps[slotIdx])
							{
								if ((prefId == Left4Utils.WeaponId.weapon_chainsaw && L4B.TeamChainsaws >= L4B.Settings.team_max_chainsaws) || (prefId > Left4Utils.MeleeWeaponId.none && L4B.TeamMelee >= L4B.Settings.team_max_melee && !hasMelee))
								{
									// Take care of the team_max_chainsaws / team_max_melee limits
								}
								else if (currWeps[0] == Left4Utils.WeaponId.none && prefId > Left4Utils.MeleeWeaponId.none && !L4B.Settings.pickups_melee_noprimary)
								{
									// Don't pickup melee weapons if we don't have a primary weapon and pickups_melee_noprimary is 0
								}
								else
									WeaponsToSearch[prefId] <- 0;
							}
							else
							{
								stop = true;
								break;
							}
						}
					}

					if (stop)
					{
						break;
					}
				}

				// But if the team is missing magnums we must also make sure to try to get one as we currently don't have one
				// (the deficit is assigned to one bot at a time, like the primary weapon categories above)
				if (deficits.magnums > 0)
				{
					WeaponsToSearch[Left4Utils.WeaponId.weapon_pistol_magnum] <- 0;
					deficits.magnums -= 1;
				}
			}
		}

		// Handle Dual Pistols
		if (hasPistol && !hasDualPistol && L4B.Settings.pickups_pistol_dual)
		{
			// We have a pistol, it's not dual, we likely aren't searching another one due to how priorities work... so add it again to get a dual
			WeaponsToSearch[Left4Utils.WeaponId.weapon_pistol] <- 0;
		}
	}

	// THROWABLES
	slotIdx = 2;
	useWeapon = (slotIdx in UseWeapons) ? UseWeapons[slotIdx] : 0;
	if (useWeapon != 0 && useWeapon == currWeps[slotIdx])
	{
		// They ordered to pickup a weapon with the "use" order and we already picked that weapon up. No need to look for other weapons
	}
	else
	{
		if (useWeapon != 0)
			WeaponsToSearch[useWeapon] <- 0; // Always add the "use" weapon, if any

		local stop = false; // If find weapon in the current Tier, stop add weapons.
		foreach (Tier, list in WeapPref[slotIdx])
		{
			if (list.len() < 2) // The list must contain at least two items: [noPref, weapon...]
				continue;

			if (list[0]) // noPref
			{
				// If noPref and slot is currently empty, add all the listed items. Order doesn't matter
				if (currWeps[slotIdx] == Left4Utils.WeaponId.none || list.find(currWeps[slotIdx]) == null)
				{
					for (local x = 1; x < list.len(); x++)
					{
						// Just take note of all the requested items, we'll build the search list later
						local prefId = list[x];
						if (prefId == Left4Utils.WeaponId.weapon_molotov)
							wantsMolotov = true;
						else if (prefId == Left4Utils.WeaponId.weapon_pipe_bomb)
							wantsPipeBomb = true;
						else if (prefId == Left4Utils.WeaponId.weapon_vomitjar)
							wantsVomitJar = true;
					}
				}
				else
				{
					stop = true;
				}
			}
			else
			{
				for (local x = 1; x < list.len(); x++)
				{
					// Just take note of the requested higher priority items, we'll build the search list later
					local prefId = list[x];
					if (prefId != currWeps[slotIdx])
					{
						if (prefId == Left4Utils.WeaponId.weapon_molotov)
							wantsMolotov = true;
						else if (prefId == Left4Utils.WeaponId.weapon_pipe_bomb)
							wantsPipeBomb = true;
						else if (prefId == Left4Utils.WeaponId.weapon_vomitjar)
							wantsVomitJar = true;
					}
					else
					{
						stop = true;
						break;
					}
				}
			}

			if (stop)
			{
				break;
			}
		}

		// TODO: This IF nesting is ugly af. I'm sure there is a better way to write this
		if (!hasMolotov && !hasPipeBomb && !hasVomitJar)
		{
			// If the slot is empty we'll pick up anything that is in our assigned priority list
			if (wantsMolotov)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_molotov] <- 0;

			if (wantsPipeBomb)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_pipe_bomb] <- 0;

			if (wantsVomitJar)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_vomitjar] <- 0;
		}
		else
		{
			// Otherwise...
			if (L4B.TeamMolotovs < L4B.Settings.team_min_molotovs)
			{
				// If there are not enough team molotovs, we'll go for the molotov
				if (!hasMolotov)
					WeaponsToSearch[Left4Utils.WeaponId.weapon_molotov] <- 0;
			}
			else
			{
				// Otherwise...
				if (L4B.TeamMolotovs == L4B.Settings.team_min_molotovs && hasMolotov)
				{
					// Do nothing or TeamMolotovs will drop below team_min_molotovs
				}
				else
				{
					if (L4B.TeamPipeBombs < L4B.Settings.team_min_pipebombs)
					{
						// If there are not enough team pipe bombs, we'll go for the pipe bomb
						if (!hasPipeBomb)
							WeaponsToSearch[Left4Utils.WeaponId.weapon_pipe_bomb] <- 0;
					}
					else
					{
						// Otherwise...
						if (L4B.TeamPipeBombs == L4B.Settings.team_min_pipebombs && hasPipeBomb)
						{
							// Do nothing or TeamPipeBombs will drop below team_min_pipebombs
						}
						else
						{
							if (L4B.TeamVomitJars < L4B.Settings.team_min_vomitjars)
							{
								// If there are not enough team vomit jars, we'll go for the vomit jar
								if (!hasVomitJar)
									WeaponsToSearch[Left4Utils.WeaponId.weapon_vomitjar] <- 0;
							}
							else
							{
								if (L4B.TeamVomitJars == L4B.Settings.team_min_vomitjars && hasVomitJar)
								{
									// Do nothing or TeamVomitJars will drop below team_min_vomitjars
								}
								else
								{
									// Otherwise we'll just follow our assigned priority list
									if (wantsMolotov && !hasMolotov)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_molotov] <- 0;

									if (wantsPipeBomb && !hasPipeBomb)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_pipe_bomb] <- 0;

									if (wantsVomitJar && !hasVomitJar)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_vomitjar] <- 0;
								}
							}
						}
					}
				}
			}
		}
	}

	// MEDKIT
	slotIdx = 3;
	useWeapon = (slotIdx in UseWeapons) ? UseWeapons[slotIdx] : 0;
	if (useWeapon != 0 && useWeapon == currWeps[slotIdx])
	{
		// They ordered to pickup a weapon with the "use" order and we already picked that weapon up. No need to look for other weapons
	}
	else
	{
		if (useWeapon != 0)
			WeaponsToSearch[useWeapon] <- 0; // Always add the "use" weapon, if any

		local stop = false; // If find weapon in the current Tier, stop add weapons.
		foreach (Tier, list in WeapPref[slotIdx])
		{
			if (list.len() < 2) // The list must contain at least two items: [noPref, weapon...]
				continue;

			if (list[0]) // noPref
			{
				// If noPref and slot is currently empty, add all the listed items. Order doesn't matter
				if (currWeps[slotIdx] == Left4Utils.WeaponId.none || list.find(currWeps[slotIdx]) == null)
				{
					for (local x = 1; x < list.len(); x++)
					{
						// Just take note of all the requested items, we'll build the search list later
						local prefId = list[x];
						if (prefId == Left4Utils.WeaponId.weapon_first_aid_kit)
							wantsMedkit = true;
						else if (prefId == Left4Utils.WeaponId.weapon_defibrillator)
							wantsDefib = true;
						else if (prefId == Left4Utils.WeaponId.weapon_upgradepack_incendiary)
							wantsUpgdInc = true;
						else if (prefId == Left4Utils.WeaponId.weapon_upgradepack_explosive)
							wantsUpgdExp = true;
					}
				}
				else
				{
					stop = true;
				}
			}
			else
			{
				for (local x = 1; x < list.len(); x++)
				{
					// Just take note of the requested higher priority items, we'll build the search list later
					local prefId = list[x];
					if (prefId != currWeps[slotIdx])
					{
						if (prefId == Left4Utils.WeaponId.weapon_first_aid_kit)
							wantsMedkit = true;
						else if (prefId == Left4Utils.WeaponId.weapon_defibrillator)
							wantsDefib = true;
						else if (prefId == Left4Utils.WeaponId.weapon_upgradepack_incendiary)
							wantsUpgdInc = true;
						else if (prefId == Left4Utils.WeaponId.weapon_upgradepack_explosive)
							wantsUpgdExp = true;
					}
					else
					{
						stop = true;
						break;
					}
				}
			}

			if (stop)
			{
				break;
			}
		}

		if (!hasMedkit && !hasDefib && !hasUpgdInc && !hasUpgdExp)
		{
			// If the slot is empty we'll pick up anything that is in our assigned priority list
			if (wantsMedkit)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_first_aid_kit] <- 0;

			if (wantsDefib)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_defibrillator] <- 0;

			if (wantsUpgdInc)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_incendiary] <- 0;

			if (wantsUpgdExp)
				WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_explosive] <- 0;
		}
		else
		{
			// Otherwise...
			if (L4B.GetNearestDeathModelWithDefibWithin(self, Origin, L4B.Settings.deads_scan_radius))
			{
				// If there is a dead survivor to defib, our top priority is the defibrillator
				if (!hasDefib)
					WeaponsToSearch[Left4Utils.WeaponId.weapon_defibrillator] <- 0; // Search one if we don't have it
			}
			else
			{
				if (wantsUpgdInc && !hasUpgdInc)
					WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_incendiary] <- 0;

				if (wantsUpgdExp && !hasUpgdExp)
					WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_explosive] <- 0;

				if (!hasUpgdInc && !hasUpgdExp)
				{
					if (L4B.TeamMedkits < L4B.Settings.team_min_medkits || self.GetHealth() < 2 || (self.GetHealth() + self.GetHealthBuffer()) < 40)
					{
						// If we need to heal or there are not enough team medkits, we'll go for the medkit
						if (!hasMedkit)
							WeaponsToSearch[Left4Utils.WeaponId.weapon_first_aid_kit] <- 0;
					}
					else
					{
						// Otherwise...
						if (L4B.TeamMedkits == L4B.Settings.team_min_medkits && hasMedkit)
						{
							// Do nothing or TeamMedkits will drop below team_min_medkits
						}
						else
						{
							if (L4B.TeamDefibs < L4B.Settings.team_min_defibs)
							{
								// If there are not enough team defibrillators, we'll go for the defibrillator
								if (!hasDefib)
									WeaponsToSearch[Left4Utils.WeaponId.weapon_defibrillator] <- 0;
							}
							else
							{
								if (L4B.TeamDefibs == L4B.Settings.team_min_defibs && hasDefib)
								{
									// Do nothing or TeamDefibs will drop below team_min_defibs
								}
								else
								{
									// Otherwise we'll just follow our assigned priority list
									if (wantsMedkit && !hasMedkit)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_first_aid_kit] <- 0;

									if (wantsDefib && !hasDefib)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_defibrillator] <- 0;

									if (wantsUpgdInc && !hasUpgdInc)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_incendiary] <- 0;

									if (wantsUpgdExp && !hasUpgdExp)
										WeaponsToSearch[Left4Utils.WeaponId.weapon_upgradepack_explosive] <- 0;
								}
							}
						}
					}
				}
			}
		}
	}

	// PILLS
	slotIdx = 4;
	useWeapon = (slotIdx in UseWeapons) ? UseWeapons[slotIdx] : 0;
	if (useWeapon != 0 && useWeapon == currWeps[slotIdx])
	{
		// They ordered to pickup a weapon with the "use" order and we already picked that weapon up. No need to look for other weapons
	}
	else
	{
		if (useWeapon != 0)
			WeaponsToSearch[useWeapon] <- 0; // Always add the "use" weapon, if any

		local stop = false; // If find weapon in the current Tier, stop add weapons.
		foreach (Tier, list in WeapPref[slotIdx])
		{
			if (list.len() < 2) // The list must contain at least two items: [noPref, weapon...]
				continue;

			if (list[0]) // noPref
			{
				// If priority must be ignored, add all the listed weapons for this slot. Order doesn't matter
				if (currWeps[slotIdx] == Left4Utils.WeaponId.none || list.find(currWeps[slotIdx]) == null)
				{
					for (local x = 1; x < list.len(); x++)
						WeaponsToSearch[list[x]] <- 0;
				}
				else
				{
					stop = true;
				}
			}
			else
			{
				for (local x = 1; x < list.len(); x++)
				{
					// Add all the preference weapons that have higher priority than the one we have in the inventory
					local prefId = list[x];
					if (prefId != currWeps[slotIdx])
						WeaponsToSearch[prefId] <- 0;
					else
					{
						stop = true;
						break;
					}
				}
			}

			if (stop)
			{
				break;
			}
		}
	}

	// Handle Ammo
	if (priAmmoPercent < L4B.Settings.pickups_wep_ammo_replenish)
	{
		// https://github.com/smilz0/Left4Bots/issues/70
		if (!hasT3Weapon || hasT3Weapon && L4B.Settings.t3_ammo_bots)
			WeaponsToSearch[Left4Utils.WeaponId.weapon_ammo] <- 0;
	}

	// Handle Upgrades
	if (!hasAmmoUpgrade)
	{
		UpgradesToSearch[Left4Utils.UpgradeWeaponId.upgrade_ammo_explosive] <- 0;
		UpgradesToSearch[Left4Utils.UpgradeWeaponId.upgrade_ammo_incendiary] <- 0;
	}
	if (!hasLaserSight)
		UpgradesToSearch[Left4Utils.UpgradeWeaponId.upgrade_laser_sight] <- 0;

	//L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - WeaponsToSearch: " + WeaponsToSearch.len() + " - UpgradesToSearch: " + UpgradesToSearch.len());
}

// Returns the bot's closest item to pick up within the given radius
::Left4Bots.AIFuncs.BotGetNearestPickupWithin <- function (radius = 200)
{
	local ret = null;
	local ent = null;
	local orig = self.GetCenter();
	local minDist = 1000000;
	local priWeaponId = Left4Utils.WeaponId.none;
	local priAmmoPercent = 100;
	local pri = Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PRIMARY);
	if (pri)
	{
		priWeaponId = Left4Utils.GetWeaponId(pri);
		priAmmoPercent = Left4Utils.GetAmmoPercent(pri);
	}

	local area = self.GetLastKnownArea();
	if (area && area.HasSpawnAttributes(NAVAREA_SPAWNATTR_CHECKPOINT))
	{
		radius = radius + 500;
	}

	if (WeaponsToSearch.len() > 0)
	{
		while (ent = Entities.FindByClassnameWithin(ent, "weapon_*", orig, radius)) // TODO: SLOW! We should find another way to do this
		{
			local entIndex = ent.GetEntityIndex();
			local weaponId = Left4Utils.GetWeaponId(ent);
			if ((weaponId in WeaponsToSearch) && entIndex != L4B.GiveItemIndex1 && entIndex != L4B.GiveItemIndex2 && L4B.IsValidPickup(ent) && !(entIndex in PickupSkip))
			{
				if (weaponId == Left4Utils.WeaponId.weapon_ammo) // prioritize weapon_ammo
				{
					return ent;
				}

				// If we are moving to defib a dead survivor and we have a defibrillator in our inventory, ignore the medkit or we'll loop replacing our defibrillator with the medkit over and over again
				if (MoveType != AI_MOVE_TYPE.Defib || weaponId != Left4Utils.WeaponId.weapon_first_aid_kit || !Left4Utils.HasDefib(self))
				{
					local dist = (orig - ent.GetCenter()).Length();
					if (dist < minDist && L4B.CanTraceToPickup(self, ent))
					{
						if (Left4Utils.GetWeaponSlotById(weaponId) == 0)
						{
							// Primary

							// Never pick back up a primary weapon we left on the ground ourselves: the closest weapon around is
							// always one of the ones we just dropped and picking it back up is what made the bots swap the same
							// weapons forever
							if (entIndex in DroppedPrimaries)
								continue;

							local ammoPercent = Left4Utils.GetAmmoPercent(ent);

							// A primary weapon on the ground that is low on ammo (< pickups_wep_ammo_replenish) is not worth
							// picking up even when it belongs to a category the team is missing: it would be dropped again a
							// few seconds later. Take it only if it holds more ammo than the weapon we have in hand (or if we
							// have no primary at all) or if its ammo is good enough (>= pickups_wep_ammo_replenish and
							// >= pickups_wep_min_ammo). Same weapon/category swaps always need more ammo, so a bot can never
							// trade its primary for a worse one and thus can't swap the same weapons back and forth forever
							local moreAmmo = ammoPercent > priAmmoPercent;
							local enoughAmmo = ammoPercent >= L4B.Settings.pickups_wep_ammo_replenish && ammoPercent >= L4B.Settings.pickups_wep_min_ammo;
							local ammoOk = priWeaponId == Left4Utils.WeaponId.none || moreAmmo || enoughAmmo;

							if (weaponId in Left4Bots.WeaponCategories && priWeaponId in Left4Bots.WeaponCategories)
							{
								local weaponCategory = Left4Bots.WeaponCategories[weaponId];
								local priWeaponCategory = Left4Bots.WeaponCategories[priWeaponId];
								if (ammoOk && (weaponCategory != priWeaponCategory || moreAmmo))
								{
									// Any other
									ret = ent;
									minDist = dist;
								}
							}
							else if (ammoOk && (weaponId != priWeaponId || moreAmmo))
							{
								// Any other
								ret = ent;
								minDist = dist;
							}
						}
						else
						{
							// Any other

							ret = ent;
							minDist = dist;
						}
					}
				}
			}
		}
	}

	if (UpgradesToSearch.len() > 0)
	{
		ent = null;
		while (ent = Entities.FindByClassnameWithin(ent, "upgrade_*", orig, radius)) // TODO: SLOW! We should find another way to do this
		{
			local weaponId = Left4Utils.GetWeaponId(ent);
			if ((weaponId in UpgradesToSearch) && (NetProps.GetPropInt(ent, "m_iUsedBySurvivorsMask") & (1 << CharId)) == 0 && !(ent.GetEntityIndex() in PickupSkip))
			{
				local dist = (orig - ent.GetCenter()).Length();
				if (dist < minDist && L4B.CanTraceToPickup(self, ent))
				{
					ret = ent;
					minDist = dist;
				}
			}
		}
	}

	return ret;
}

// Called to initialize the current order when the order starts or its MOVE resumes after an higher priority MOVE
::Left4Bots.AIFuncs.BotInitializeCurrentOrder <- function ()
{
	// Whatever the previous MovePos was, our order has higher priority, so let's start moving...
	MoveType = AI_MOVE_TYPE.Order;

	if (CurrentOrder.OrderType == "lead")
	{
		// If we are coming back to leading after an higher priority move we need to check if we already moved ahead on the flow, so let's force the BotFinalizeCurrentOrder
		BotFinalizeCurrentOrder();
	}
	else if (CurrentOrder.OrderType == "heal")
	{
		// But do we have a medkit?
		if (!Left4Utils.HasMedkit(self))
		{
			// Nope, nothing to do then
			//L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " can't execute 'heal' order; no medkit in inventory");

			BotFinalizeCurrentOrder();
			return;
		}

		self.SwitchToItem("weapon_first_aid_kit");

		if (CurrentOrder.DestEnt.GetPlayerUserId() == self.GetPlayerUserId())
		{
			// We have to heal ourselves, we don't really need to move
			MovePos = Origin; // Set this or BotThink_Orders will call BotInitializeCurrentOrder again

			BotFinalizeCurrentOrder();
		}
		else
			BotMoveTo(CurrentOrder.DestEnt.GetOrigin(), true);
	}
	else if (CurrentOrder.OrderType == "tempheal")
	{
		// But do we have pills/adrenaline?
		local item = ::Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PILLS);
		if (!item || !item.IsValid())
		{
			// Nope, nothing to do then
			//L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " can't execute 'tempheal' order; no pills/adrenaline in inventory");

			BotFinalizeCurrentOrder();
			return;
		}

		self.SwitchToItem(item.GetClassname());

		// We have to heal ourselves, we don't really need to move
		MovePos = Origin; // Set this or BotThink_Orders will call BotInitializeCurrentOrder again

		BotFinalizeCurrentOrder();
	}
	else
	{
		// If the order has a DestPos, we'll move there, otherwise we'll move to DestEnt's origin
		// If both DestPos and DestEnt are null we call the current order finalization
		if (CurrentOrder.DestPos)
		{
			if (L4B.Settings.moveto_nav && (CurrentOrder.OrderType == "scavenge" || CurrentOrder.OrderType == "carry"))
				BotMoveToNav(CurrentOrder.DestPos, true);
			else
				BotMoveTo(CurrentOrder.DestPos, true);
		}
		else if (CurrentOrder.DestEnt)
		{
			if (L4B.Settings.moveto_nav && (CurrentOrder.OrderType == "scavenge" || CurrentOrder.OrderType == "carry"))
				BotMoveToNav(CurrentOrder.DestEnt.GetOrigin(), true);
			else
				BotMoveTo(CurrentOrder.DestEnt.GetOrigin(), true);
		}
		else
			BotFinalizeCurrentOrder();
	}
}

// Called to finalize the current order after the order's destination has been reached (or there was no destination at all)
// Makes the bot (self) do whatever he has to do in order to complete the current order
::Left4Bots.AIFuncs.BotFinalizeCurrentOrder <- function ()
{
	if (!CurrentOrder)
	{
		L4B.Logger.Error("[AI]" + self.GetPlayerName() + " - Finalizing current order without a current order!");

		NeedMove = 0;
		MovePos = null;
		MovePosReal = null;
		MoveType = AI_MOVE_TYPE.None;
		return;
	}

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Finalizing order: " + L4B.BotOrderToString(CurrentOrder));

	local orderComplete = true;
	switch (CurrentOrder.OrderType)
	{
		case "lead":
		{
			local nextPos = Left4Utils.GetFarthestPathableFlowPos(self, L4B.Settings.lead_max_segment, L4B.Settings.lead_dontstop_ondamaging, L4B.Settings.lead_detour_maxdist, L4B.Settings.lead_check_ground, L4B.Settings.lead_debug_duration);
			if (nextPos)
			{
				if ((nextPos - Origin).Length() >= L4B.Settings.lead_min_segment)
				{
					if (!CurrentOrder.DestPos)
					{
						// This was a Start lead order from a player (CurrentOrder.From contains the entity of the player)
						if (CurrentOrder.From && CurrentOrder.From.IsValid())
							L4B.Logger.Info("[AI]" + self.GetPlayerName() + " started leading; order from: " + CurrentOrder.From.GetPlayerName());
						else
							L4B.Logger.Info("[AI]" + self.GetPlayerName() + " started leading; order from: null");

						if ((CurTime - L4B.LastLeadStartVocalize) >= L4B.Settings.lead_vocalize_interval)
						{
							L4B.SpeakRandomVocalize(self, L4B.VocalizerLeadStart, RandomFloat(0.4, 0.9));
							L4B.LastLeadStartVocalize = CurTime;
						}
					}

					// Self add another "lead" order but with the next position as DestPos so we can start/continue travel
					///L4B.BotOrderAppend(self, "lead", null, null, nextPos);
					/// Avoid the ^slow GetScriptScope(), if possible
					//local order = { OrderType = "lead", From = null, DestEnt = null, DestPos = nextPos, DestLookAtPos = null, CanPause = true, DestRadius = L4B.Settings.move_end_radius_lead, MaxSeparation = L4B.Settings.lead_max_separation };
					//Orders.append(order);
					//L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Appended order (queue pos. " + Orders.len() + "): " + L4B.BotOrderToString(order));
					orderComplete = false; // This way is better

					// Update CurrentOrder.DestPos with the next segment's end
					CurrentOrder.DestPos = nextPos;
					L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - CurrentOrder.DestPos updated: " + CurrentOrder.DestPos);

					// Is this the lead's first or a resume MOVE?
					if (!MovePos)
						BotMoveTo(CurrentOrder.DestPos, true); // Yes. We need to start the move here or BotThink_Orders will call BotFinalizeCurrentOrder resulting in an infinite loop
				}
				else
				{
					// Travel is done
					if (!CurrentOrder.DestPos)
					{
						// This was a Start lead order from a player, so the travel didn't even start
						L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " can't start leading; goal already reached");

						if (CurrentOrder.From && !L4B.IsSurvivorInCheckpoint(self))
							L4B.SpeakRandomVocalize(self, L4B.VocalizerLeadStop, RandomFloat(0.5, 1.0));
					}
					else
					{
						// It was a continuation of the travel, so it's a legit end of the travel
						L4B.Logger.Info("[AI]" + self.GetPlayerName() + " stopped leading; goal reached");

						if (CurrentOrder.From && !L4B.IsSurvivorInCheckpoint(self))
							L4B.SpeakRandomVocalize(self, L4B.VocalizerLeadStop, RandomFloat(0, 0.5));
					}
				}
			}
			else
			{
				// Not supposed to happen but we'll just end the travel here
				if (!CurrentOrder.DestPos)
				{
					// This was a Start lead order from a player, so the travel didn't even start
					L4B.Logger.Error("[AI]" + self.GetPlayerName() + " can't start leading; nextPos is null!");

					DoEntFire("!self", "SpeakResponseConcept", "PlayerNo", RandomFloat(0.5, 1.0), null, self);
				}
				else
				{
					// It was a continuation of the travel, so it's an "abnormal" end of the travel
					L4B.Logger.Error("[AI]" + self.GetPlayerName() + " stopped leading; nextPos is null!");

					if (CurrentOrder.From && !L4B.IsSurvivorInCheckpoint(self))
						L4B.SpeakRandomVocalize(self, L4B.VocalizerLeadStop, RandomFloat(0, 0.5));
				}
			}
			break;
		}
		case "witch":
		{
			if (CurrentOrder.DestEnt && CurrentOrder.DestEnt.IsValid() && ("LookupAttachment" in CurrentOrder.DestEnt))
			{
				local attachId = CurrentOrder.DestEnt.LookupAttachment("forward");

				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Found witch 'forward' attachment id: " + attachId);

				// Shoot 3 bullets to her head as quick as possible (if using slow weapons like pump shotguns the bullets will be 2 but usually 1 is enough)
				/*NetProps.SetPropInt(self, "m_fFlags", NetProps.GetPropInt(self, "m_fFlags") | (1 << 5)); // set FL_FROZEN for the entire duration of the 3 shoots
				Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Bots.BotShootAtEntityAttachment.bindenv(::Left4Bots)(params.bot, params.entity, params.attachmentid ), { bot = self, entity = CurrentOrder.DestEnt, attachmentid = attachId });
				Left4Timers.AddTimer(null, 0.5, @(params) ::Left4Bots.BotShootAtEntityAttachment.bindenv(::Left4Bots)(params.bot, params.entity, params.attachmentid ), { bot = self, entity = CurrentOrder.DestEnt, attachmentid = attachId });
				Left4Timers.AddTimer(null, 0.9, @(params) ::Left4Bots.BotShootAtEntityAttachment.bindenv(::Left4Bots)(params.bot, params.entity, params.attachmentid, true ), { bot = self, entity = CurrentOrder.DestEnt, attachmentid = attachId }); // this will unset FL_FROZEN at the end*/

				//lxc no need freeze bot anymore
				BotSetAim(AI_AIM_TYPE.Witch, CurrentOrder.DestEnt, 1); //if witch death, will auto release attack button
				Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
			}
			else
				L4B.Logger.Error("[AI]" + self.GetPlayerName() + " - Witch has no LookupAttachment!");

			break;
		}
		case "use":
		{
			L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is using " + CurrentOrder.DestEnt);

			L4B.PlayerPressButton(self, BUTTON_USE,  CurrentOrder.HoldTime, CurrentOrder.DestEnt.GetCenter(), 0, 0, true);

			break;
		}
		case "carry":
		{
			L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is carrying " + CurrentOrder.DestEnt);

			//lxc switch to new method
			L4B.PickupFailsafe(self, CurrentOrder.DestEnt);
			//Left4Timers.AddTimer(null, L4B.Settings.pickups_failsafe_delay, @(params) ::Left4Bots.PickupFailsafe.bindenv(::Left4Bots)(params.bot, params.item), { bot = self, item = CurrentOrder.DestEnt });
			L4B.PlayerPressButton(self, BUTTON_USE,  CurrentOrder.HoldTime, CurrentOrder.DestEnt.GetCenter(), 0, 0, true);

			// Do not complete the order if we need to carry this item
			orderComplete = !CurrentOrder.Param1 || Left4Utils.GetWeaponSlotById(CurrentOrder.Param1) != 5;

			break;
		}
		case "scavenge":
		{
			if (CurrentOrder.DestPos)
			{
				if (L4B.Settings.scavenge_pour)
				{
					// Pour
					if (NetProps.GetPropInt(L4B.ScavengeUseTarget, "m_useActionOwner") > 0)
					{
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " can't pour; pour target is busy. Pausing...");
						BotPause();
					}
					else
					{
						L4B.CarryItemStop(self);
						L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " is pouring");
						L4B.PlayerPressButton(self, BUTTON_ATTACK, 0.0, L4B.ScavengeUseTarget, 0, 0, true);
					}
				}
				else
				{
					// Drop it
					L4B.CarryItemStop(self);
					L4B.DropCarryItem(self);
				}
			}
			else
			{
				L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is carrying " + CurrentOrder.DestEnt);

				//lxc switch to new method
				L4B.PickupFailsafe(self, CurrentOrder.DestEnt);
				//Left4Timers.AddTimer(null, L4B.Settings.pickups_failsafe_delay, @(params) ::Left4Bots.PickupFailsafe.bindenv(::Left4Bots)(params.bot, params.item), { bot = self, item = CurrentOrder.DestEnt });
				L4B.PlayerPressButton(self, BUTTON_USE,  CurrentOrder.HoldTime, CurrentOrder.DestEnt.GetCenter(), 0, 0, true);

				CurrentOrder.DestPos = L4B.ScavengeUseTargetPos;
				if (L4B.Settings.scavenge_pour)
					CurrentOrder.DestRadius <- L4B.Settings.move_end_radius_pour;
				else
					CurrentOrder.DestRadius <- L4B.Settings.scavenge_drop_radius - 20;

				BotMoveTo(CurrentOrder.DestPos, true);

				// Do not complete the order, we need to carry this item to the pour target
				orderComplete = false;
			}

			break;
		}
		case "deploy":
		{
			L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is deploying " + CurrentOrder.DestEnt);

			// Disable the AI stuff for a while so the bot doesn't switch back to medkit before finishing the deploy
			HurryUntil = Left4Utils.Max(HurryUntil, CurTime + 5);

			L4B.PlayerPressButton(self, BUTTON_USE,  CurrentOrder.HoldTime, CurrentOrder.DestEnt.GetCenter(), 0, 0, true);

			Left4Timers.AddTimer(null, 1, @(params) params.bot.SwitchToItem(params.cls), { bot = self, cls = Left4Utils.StringReplace(CurrentOrder.DestEnt.GetClassname(), "_spawn", "") });

			Left4Timers.AddTimer(null, 2, @(params) ::Left4Bots.DoDeployUpgrade.bindenv(::Left4Bots)(params.bot), { bot = self });

			break;
		}
		case "heal":
		{
			if (Left4Utils.HasMedkit(self))
			{
				if (ActiveWeapon && ActiveWeapon.GetClassname() == "weapon_first_aid_kit")
				{
					// Are we ready to use the medkit?
					if (CurTime > NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack") + 0.1) // <- Add a little delay or the animation will be bugged
					{
						// Yes
						L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is healing " + CurrentOrder.DestEnt.GetPlayerName());

						if (CurrentOrder.DestEnt.GetPlayerUserId() == self.GetPlayerUserId())
							L4B.PlayerPressButton(self, BUTTON_ATTACK, CurrentOrder.HoldTime, null, 0, 0, true); // <- NOTE: Vanilla AI will likely interrupt the healing if lockLook is false
						else
						{
							L4B.PlayerPressButton(self, BUTTON_SHOVE,  CurrentOrder.HoldTime, CurrentOrder.DestEnt.GetCenter(), 0, 0, true);

							// This will check if the healing started and the healing target is the right target. If not, it will abort the healing and the current order and will re-add the order to try again
							Left4Timers.AddTimer(null, 0.8, @(params) ::Left4Bots.CheckHealingTarget.bindenv(::Left4Bots)(params.bot, params.order), { bot = self, order = CurrentOrder });
						}
					}
					else
						orderComplete = false; // must wait
				}
				else
				{
					orderComplete = false; // must wait
					self.SwitchToItem("weapon_first_aid_kit");
				}
			}
			else
				L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " can't execute 'heal' order; no medkit in inventory");

			break;
		}
		case "tempheal":
		{
			local item = ::Left4Utils.GetInventoryItemInSlot(self, INV_SLOT_PILLS);
			if (item && item.IsValid())
			{
				if (ActiveWeapon && ActiveWeapon.GetClassname() == item.GetClassname())
				{
					// Are we ready to use the pills/adrenaline?
					if (CurTime > NetProps.GetPropFloat(ActiveWeapon, "m_flNextPrimaryAttack") + 0.1) // <- Add a little delay or the animation will be bugged
					{
						// Yes
						L4B.Logger.Info("[AI]" + self.GetPlayerName() + " is temphealing");

						L4B.PlayerPressButton(self, BUTTON_ATTACK, CurrentOrder.HoldTime, null, 0, 0, true); // <- NOTE: Vanilla AI will likely interrupt the healing if lockLook is false
					}
					else
						orderComplete = false; // must wait
				}
				else
				{
					orderComplete = false; // must wait
					self.SwitchToItem(item.GetClassname());
				}
			}
			else
				L4B.Logger.Warning("[AI]" + self.GetPlayerName() + " can't execute 'tempheal' order; no pills/adrenaline in inventory");

			break;
		}
		case "goto":
		{
			if (CurrentOrder.From && !L4B.IsSurvivorInCheckpoint(self))
				L4B.SpeakRandomVocalize(self, L4B.VocalizerGotoStop, RandomFloat(0.1, 0.6));

			break;
		}
		case "follow":
		{
			L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Followed ent is in range");

			// Start the Pause if needed
			if (L4B.Bots.len() >= L4B.Survivors.len())
			{
				BotPause();
				orderComplete = false;
			}

			break;
		}
		case "wait":
		{
			// https://github.com/smilz0/Left4Bots/issues/2
			local gEnt = NetProps.GetPropEntity(self, "m_hGroundEntity");
			if (gEnt && gEnt.IsValid() && gEnt.GetClassname() == "func_elevator")
			{
				// Cancel the current wait order if its wait location is in an elevator
				L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling wait order with wait position in elevator");

				BotCancelCurrentOrder(); // This is actually needed. orderComplete = true does not reset the MOVE
			}
			else
			{
				if (MovePos && !Waiting && gEnt && gEnt.IsValid()) // <- only when the bot is not airborne
				{
					L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Wait position is in range");

					// Give control back to the vanilla AI
					BotReset();

					// But don't let it move
					NetProps.SetPropInt(self, "movetype", 0);

					self.SetVelocity(Vector(0, 0, 0)); // This will reset the bot's animation from running to idle

					if (L4B.Settings.wait_crouch)
						NetProps.SetPropInt(self, "m_afButtonForced", NetProps.GetPropInt(self, "m_afButtonForced") | BUTTON_DUCK);

					Waiting = true;
				}

				orderComplete = false;
			}

			break;
		}
		case "destroy":
		{
			if (CurrentOrder.DestEnt && CurrentOrder.DestEnt.IsValid())
			{
				if (ActiveWeapon && L4B.IsRangedWeapon(ActiveWeaponId, ActiveWeaponSlot) && ActiveWeapon.Clip1() > 0 && !NetProps.GetPropInt(ActiveWeapon, "m_bInReload"))
				{
					// Shoot 3 bullets to the gascans as quick as possible (if using slow weapons like pump shotguns the bullets will be 2 but usually 1 is enough)
					/*NetProps.SetPropInt(self, "m_fFlags", NetProps.GetPropInt(self, "m_fFlags") | (1 << 5)); // set FL_FROZEN for the entire duration of the 3 shoots
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Bots.BotShootAtEntity.bindenv(::Left4Bots)(params.bot, params.entity ), { bot = self, entity = CurrentOrder.DestEnt });
					Left4Timers.AddTimer(null, 0.5, @(params) ::Left4Bots.BotShootAtEntity.bindenv(::Left4Bots)(params.bot, params.entity ), { bot = self, entity = CurrentOrder.DestEnt });
					Left4Timers.AddTimer(null, 0.9, @(params) ::Left4Bots.BotShootAtEntity.bindenv(::Left4Bots)(params.bot, params.entity, true ), { bot = self, entity = CurrentOrder.DestEnt }); // this will unset FL_FROZEN at the end*/

					//lxc no need freeze bot anymore
					BotSetAim(AI_AIM_TYPE.Shoot, CurrentOrder.DestEnt.GetCenter(), 0.2); //The time for a complete cycle is 1.6667s
					Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
				}
			}
			else
				L4B.Logger.Error("[AI]" + self.GetPlayerName() + " - DestEnt no longer valid!");

			orderComplete = false; // Assume we failed to ignite the gascans and we need to retry. Actual ignite success will be handled by the "PropExplosion" concept (or CurrentOrder.DestEnt no longer valid)

			break;
		}
		default:
		{
			// Do nothing
		}
	}

	if (orderComplete)
	{
		//lxc reset bot
		if (MovePos)
			BotReset();

		NeedMove = 0;
		MovePos = null;
		MovePosReal = null;
		MoveType = AI_MOVE_TYPE.None;
		CurrentOrder = null; // Order is done

		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - CurrentOrder done. " + Orders.len() + " order(s) in queue.");
	}
	else
		L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - CurrentOrder not done yet");
}

// Returns all the orders (current and queued) matching the given parameters
::Left4Bots.AIFuncs.BotGetOrders <- function (orderType = null, destEnt = null, param1 = null)
{
	local ret = {};
	local idx = 0;

	if (CurrentOrder && (!orderType || CurrentOrder.OrderType == orderType) && (!destEnt || CurrentOrder.DestEnt == destEnt) && (!param1 || CurrentOrder.Param1 == param1))
		ret[idx++] <- CurrentOrder;

	for (local i = 0; i < Orders.len(); i++)
	{
		if ((!orderType || Orders[i].OrderType == orderType) && (!destEnt || Orders[i].DestEnt == destEnt) && (!param1 || Orders[i].Param1 == param1))
			ret[idx++] <- Orders[i];
	}

	return ret;
}

// Cancel the current order (does not affect the orders in the queue)
::Left4Bots.AIFuncs.BotCancelCurrentOrder <- function ()
{
	if (!CurrentOrder)
		return;

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling order: " + L4B.BotOrderToString(CurrentOrder));

	if (MoveType == AI_MOVE_TYPE.Order)
		BotMoveReset(); // Inside a reserved pass this leaves the crossing active until exit.

	if (CurrentOrder.OrderType == "scavenge" || CurrentOrder.OrderType == "carry")
	{
		L4B.CarryItemStop(self);
		L4B.DropCarryItem(self);
	}

	CurrentOrder = null;
}

// Cancel the given order (it can be either the current or a queued one)
::Left4Bots.AIFuncs.BotCancelOrder <- function (order)
{
	if (!order)
		return;

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling the order: " + L4B.BotOrderToString(order));

	for (local i = Orders.len() - 1; i >= 0; i--)
	{
		if (Orders[i] == order)
			Orders.remove(i);
	}
	if (CurrentOrder == order)
		BotCancelCurrentOrder();

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Orders still in queue: " + Orders.len());
}

// Cancel all the orders (current and queued) matching the given parameters
::Left4Bots.AIFuncs.BotCancelOrders <- function (orderType = null, destEnt = null, param1 = null)
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling all the orders with: orderType = " + orderType + ", destEnt = " + destEnt + ", param1 = " + param1);

	for (local i = Orders.len() - 1; i >= 0; i--)
	{
		if ((!orderType || Orders[i].OrderType == orderType) && (!destEnt || Orders[i].DestEnt == destEnt) && (!param1 || Orders[i].Param1 == param1))
			Orders.remove(i);
	}
	if (CurrentOrder && (!orderType || CurrentOrder.OrderType == orderType) && (!destEnt || CurrentOrder.DestEnt == destEnt) && (!param1 || CurrentOrder.Param1 == param1))
		BotCancelCurrentOrder();

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Orders still in queue: " + Orders.len());
}

// Cancel all the auto (From = null) orders (current and queued) matching the given parameters
::Left4Bots.AIFuncs.BotCancelAutoOrders <- function (orderType = null, destEnt = null, param1 = null)
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling all the auto orders with: orderType = " + orderType + ", destEnt = " + destEnt + ", param1 = " + param1);

	for (local i = Orders.len() - 1; i >= 0; i--)
	{
		if (Orders[i].From == null && (!orderType || Orders[i].OrderType == orderType) && (!destEnt || Orders[i].DestEnt == destEnt) && (!param1 || Orders[i].Param1 == param1))
			Orders.remove(i);
	}
	if (CurrentOrder && CurrentOrder.From == null && (!orderType || CurrentOrder.OrderType == orderType) && (!destEnt || CurrentOrder.DestEnt == destEnt) && (!param1 || CurrentOrder.Param1 == param1))
		BotCancelCurrentOrder();

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Orders still in queue: " + Orders.len());
}

// Cancel all the orders (current and queued) with a DestEnt of class 'destEntClass'
::Left4Bots.AIFuncs.BotCancelOrdersDestEnt <- function (destEntClass)
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling all the orders with DestEnt of class: " + destEntClass);

	for (local i = Orders.len() - 1; i >= 0; i--)
	{
		if (Orders[i].DestEnt && Orders[i].DestEnt.GetClassname() == destEntClass)
			Orders.remove(i);
	}
	if (CurrentOrder && CurrentOrder.DestEnt && CurrentOrder.DestEnt.GetClassname() == destEntClass)
		BotCancelCurrentOrder();

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Orders still in queue: " + Orders.len());
}

// Cancel the current defib action
::Left4Bots.AIFuncs.BotCancelDefib <- function ()
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling defib");

	// MOVE stuff
	if (MoveType == AI_MOVE_TYPE.Defib)
		BotMoveReset();
}

// Cancel everything (current/queued orders, current pickup, anything)
::Left4Bots.AIFuncs.BotCancelAll <- function ()
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " - Cancelling everything");

	// Orders stuff
	BotCancelOrders();

	// MOVE stuff
	//if (MoveType != AI_MOVE_TYPE.None)
		BotMoveReset();

	// Door stuff
	DoorEnt = null;
	DoorZ = 0;
	DoorAct = AI_DOOR_ACTION.None;

	// Just in case...
	NetProps.SetPropInt(self, "m_fFlags", NetProps.GetPropInt(self, "m_fFlags") & ~(1 << 5)); // unset FL_FROZEN
	NetProps.SetPropInt(self, "m_afButtonDisabled", NetProps.GetPropInt(self, "m_afButtonDisabled") & (~BUTTON_ATTACK)); // enable FIRE button
	NetProps.SetPropInt(self, "m_afButtonForced", 0); // clear forced buttons

	/*
	L4B.CarryItemStop(self);
	CarryItem = null;
	CarryItemWeaponId = 0;
	*/

	// Aim stuff
	BotUnSetAim();
	OrderHuman = null;
	OrderTarget = null;

	// Minigun
	if (NetProps.GetPropInt(self, "m_usingMountedWeapon") > 0)
		L4B.PlayerPressButton(self, BUTTON_USE);
}

// Check if the bot should pause what he is doing. Handles the Paused flag and the RESET command
// canStartPause tells whether the bot can start a pause or not. It has no effect on ending a previously started pause
// maxSeparation is the max distance from the other survivors (0 = no check)
// followEnt if not null it's the entity we need to follow
// if followEnt is not null, followRange is the maximum distance from followEnt before we need to move to follow again (we'll stay in Pause if within this range from followEnt)
// followEnt and followRange have no effect on the logics to start the pause, only for the stop. The pause will be started in BotThink_Orders when we're within DestRadius from our followEnt
// Scripted travel can leave Witch checks to the route planner; other activities keep the proximity check.
// Returns true if the bot is in pause, false if not
::Left4Bots.AIFuncs.BotIsInPause <- function (canStartPause = true, isHealOrder = false, isLeadOrder = false, maxSeparation = 0, followEnt = null, followRange = 150, checkWitches = true)
{
	if (Paused == 0)
	{
		// Should we start the pause?
		if (canStartPause && L4B.Bots.len() >= L4B.Survivors.len())
		{
			local r = L4B.BotShouldStartPause(self, UserId, Origin, SM_IsStuck, isHealOrder, isLeadOrder, maxSeparation, checkWitches);
			if (r)
				BotPause(r); // Yes, let's give control back to the vanilla AI
		}
	}
	else if (followEnt || (CurTime - Paused) >= L4B.Settings.pause_min_time) // Only stop the pause if at least pause_min_time seconds passed, or we are following someone
	{
		// Should we stop the pause?

		if ((!followEnt || (followEnt.GetOrigin() - Origin).Length() > followRange) && L4B.BotShouldStopPause(self, UserId, Origin, SM_IsStuck, isHealOrder, isLeadOrder, maxSeparation, checkWitches))
			BotUnPause(); // Yes, unpause and refresh the last MOVE if needed
	}
	return (Paused != 0);
}

// Starts a pause with the given 'reason'
::Left4Bots.AIFuncs.BotPause <- function (reason = true)
{
	if (Paused != 0 || (WitchMovePlan && WitchMovePlan.kind == "detour" && L4B.WitchAvoidance.HasInsidePass(self, Origin, CurTime)))
		return;

	Paused = CurTime;
	BotOnPause(reason);
}

// Stops the current pause
::Left4Bots.AIFuncs.BotUnPause <- function ()
{
	if (Paused == 0)
		return;

	Paused = 0;
	BotOnResume();
}

// Called when the bot starts the pause
::Left4Bots.AIFuncs.BotOnPause <- function (reason = true)
{
	WitchMovePlan = null;
	if (MovePos)
		BotReset();

	// Reset movetype if needed
	Waiting = false;
	if (NetProps.GetPropInt(self, "movetype") == 0)
		NetProps.SetPropInt(self, "movetype", 2);
	NetProps.SetPropInt(self, "m_afButtonForced", NetProps.GetPropInt(self, "m_afButtonForced") & (~BUTTON_DUCK));

	// reason is actually the return value of L4B.BotShouldStartPause (but cannot be false here)
	// - ent (entity of the special infected / tank / witch that is the reason to start the pause)
	// - 1 (common infected horde)
	// - true (any other reason)
	if (reason == true)
		reason = "other";
	else if (reason == 1)
	{
		reason = "horde";
		if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_horde_chance)
			DoEntFire("!self", "SpeakResponseConcept", "PlayerIncoming", RandomFloat(0, 0.8), null, self);
	}
	else
	{
		if (reason.GetClassname() == "witch")
		{
			if (L4B.Settings.witch_autocrown)
			{
				if (ActiveWeapon && ActiveWeapon.GetClassname().find("shotgun") != null)
					L4B.BotOrderAdd(self, "witch", null, reason, null, null, 0, false);
			}

			reason = "witch";
			if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_witch_chance)
				DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnWitch", RandomFloat(0, 0.8), null, self);
		}
		else
		{
			// player
			switch (reason.GetZombieType())
			{
				case Z_SMOKER:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "smoker";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnSmoker", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_BOOMER:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "boomer";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnBoomer", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_HUNTER:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "hunter";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnHunter", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_SPITTER:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "spitter";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnSpitter", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_JOCKEY:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "jockey";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnJockey", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_CHARGER:
				{
					Left4Timers.AddTimer(null, 0.01, @(params) ::Left4Utils.BotCmdAttack(params.bot, params.target), { bot = self, target = reason });

					reason = "charger";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_special_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnCharger", RandomFloat(0, 0.8), null, self);

					break;
				}
				case Z_TANK:
				{
					reason = "tank";
					if (RandomInt(1, 100) <= L4B.Settings.vocalizer_onpause_tank_chance)
						DoEntFire("!self", "SpeakResponseConcept", "PlayerWarnTank", RandomFloat(0, 0.8), null, self);

					break;
				}
				default:
				{
					reason = "unknown";
				}
			}
		}
	}

	L4B.CarryItemStop(self);
	L4B.DropCarryItem(self);

	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " [P] (" + reason + ")");
	if (L4B.Settings.pause_debug)
		Say(self, "[P] (" + reason + ")", false);
}

// Called when the bot stops the pause
::Left4Bots.AIFuncs.BotOnResume <- function ()
{
	L4B.Logger.Debug("[AI]" + self.GetPlayerName() + " [->]");
	if (L4B.Settings.pause_debug)
		Say(self, "[->]", false);

	// https://github.com/smilz0/Left4Bots/issues/91
	if (MovePos)
		NeedMove = 2; // Refresh previous MOVE

	if (MoveType == AI_MOVE_TYPE.Order && CurrentOrder.OrderType == "lead")
	{
		if (CurrentOrder.DestPos)
		{
			// If we are executing a "lead" order and, during the pause, we moved ahead of the next position, the last MOVE will take us backwards. Better finalize the order to re-calc the next position from here
			BotFinalizeCurrentOrder();
		}
// https://github.com/smilz0/Left4Bots/issues/91
//		else if (MovePos)
//			NeedMove = 2; // Refresh previous MOVE

		if ((CurTime - L4B.LastLeadStartVocalize) >= L4B.Settings.lead_vocalize_interval)
		{
			L4B.SpeakRandomVocalize(self, L4B.VocalizerLeadStart, RandomFloat(0.4, 0.9));
			L4B.LastLeadStartVocalize = CurTime;
		}
	}
// https://github.com/smilz0/Left4Bots/issues/91
//	else if (MovePos)
//		NeedMove = 2; // Refresh previous MOVE
}

//lxc
::Left4Bots.AIFuncs.LockShoot <- function ()
{
	if (OrderHuman && AimType <= AI_AIM_TYPE.Low && (ActiveWeaponSlot == 0 || (ActiveWeaponSlot == 1 && ActiveWeapon.GetClassname().find("pistol") != null)) && CurTime >= NetProps.GetPropFloat(self, "m_flNextShoveTime") && !NetProps.GetPropInt(ActiveWeapon, "m_bInReload"))
	{
		//lxc check commander
		if (!OrderHuman.IsValid() || OrderHuman.IsDying() || OrderHuman.IsDead() || !OrderHuman.IsSurvivor())
		{
			OrderHuman = null;
			OrderTarget = null;
			BotUnSetAim();
			return;
		}
		else if (OrderHuman.IsImmobilized() || OrderHuman.IsDominatedBySpecialInfected())
		{
			return;
		}

		if (OrderTarget)
		{
			if (OrderTarget.IsValid() && NetProps.GetPropInt(OrderTarget, "m_lifeState") <= 0)
			{
				if (Left4Utils.CanTraceTo(self, OrderTarget, L4B.Settings.tracemask_others))
				{
					BotSetAim(AI_AIM_TYPE.Low, OrderTarget, 0.2);
					Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
					return;
				}
			}
			else
				OrderTarget = null;
		}
		else if (OrderHuman.IsFiringWeapon())
		{
			local t = Left4Utils.GetLookingTargetEx(OrderHuman, L4B.Settings.tracemask_others);
			if (t)
			{
				if (t.ent)
				{
					//filter infected, player and unkillable entity, there may be some missing
					local cname = t.ent.GetClassname();
																															// [512] : Damage Activates
					if (cname != "infected" && cname != "prop_door_rotating" && (t.ent.GetHealth() > 0 || (cname == "func_button" && (NetProps.GetPropInt(t.ent, "m_spawnflags") & 512))))
					{
						if (!t.ent.IsPlayer())
						{
															//lxc with this flags means survivor can't break it
							if (cname != "func_breakable" || (NetProps.GetPropInt(t.ent, "m_spawnflags") & 8192) == 0)
							{
								OrderTarget = t.ent;
								return;
							}
						}
						else if (t.ent.IsSurvivor())
							return;
					}
				}

				if (Left4Utils.CanTraceToPos(self, t.pos, L4B.Settings.tracemask_others))
				{
					BotSetAim(AI_AIM_TYPE.Low, t.pos, 0.2);
					Left4Utils.PlayerForceButton(self, BUTTON_ATTACK);
					return;
				}
			}
		}
		if (AimType == AI_AIM_TYPE.Low)
			BotUnSetAim();
	}
}

//lxc
::Left4Bots.AIFuncs.BotSetAim <- function (type, target, duration, pitch = 0, yaw = 0, head = true)
{
	if (target) //lxc if no target, cancel aim (for "heal self","tempheal","deploy" order)
	{
		AimType = type;
		AimHead = head;
		if (target != AimEnt) // keep Aim_StartTime if target not changed, so we can calculate the past time.
			Aim_StartTime = CurTime;
		Aim_Duration = duration;
		Aim_TimeStamp = CurTime + Aim_Duration;
		AimPitch = pitch;
		AimYaw = yaw;
		if (LastAimTime != CurTime)
			LastAimAngles = null;

		if (typeof(target) == "instance")
		{
			AimEnt = target;
			AimPos = null;
		}
		else //if (typeof(target) == "Vector")
		{
			AimEnt = null;
			AimPos = target;
		}
	}
	else
		BotUnSetAim();
}

::Left4Bots.AIFuncs.BotUnSetAim <- function ()
{
	AimType = AI_AIM_TYPE.None;
	AimHead = true;
	Aim_Duration = 0;
	Aim_TimeStamp = 0;
	AimEnt = null;
	AimPos = null;
	AimPitch = 0;
	AimYaw = 0;

	//lxc release attack button and don't stop other order //TODO find a better way to do this
	if (Left4Utils.IsButtonForced(self, BUTTON_ATTACK))
	{
		if (!AttackButtonForced)
			Left4Utils.PlayerUnForceButton(self, BUTTON_ATTACK);
		// not cause problem in testing, but who knows?
		NetProps.SetPropInt(ActiveWeapon, "m_releasedFireButton", 1);
	}
}

//lxc if only aim in "weapon_fire" event, bots will keep shaking their head, which will also cause them to slow down, so need to always set the eye angles.
::Left4Bots.AIFuncs.BotAim <- function (close = false, fixtime = 1.0 / 30.0)
{
	if (AimType != AI_AIM_TYPE.None)
	{
		// Aim at the last tick, then close
		if (CurTime >= Aim_TimeStamp && (CurTime - Aim_TimeStamp > fixtime || !(close = true)))
		{
			close = true;
		}
		else if (AimEnt)
		{
			// if target is invalid or dead, delete it
			if (AimEnt.IsValid() && NetProps.GetPropInt(AimEnt, "m_lifeState") <= 1) // 1 - dying, 2 - dead
			{
				BotLookAt(L4B.GetHitPos(AimEnt, AimHead), AimPitch, AimYaw);
				// if target is about to die, hold fire and wait timeout
				if (Left4Utils.IsButtonForced(self, BUTTON_ATTACK) && NetProps.GetPropInt(AimEnt, "m_lifeState") > 0)
				{
					Left4Utils.PlayerUnForceButton(self, BUTTON_ATTACK);
					NetProps.SetPropInt(ActiveWeapon, "m_releasedFireButton", 1);
				}
			}
			else
				close = true;
		}
		else if (AimPos)
		{
			BotLookAt(AimPos, AimPitch, AimYaw);
		}
		else
		{
			close = true;
		}

		if (close)
		{
			BotUnSetAim();
		}
		else
		{
			// Full Automatic Weapon, so we don't need release attack button
			NetProps.SetPropInt(ActiveWeapon, "m_isHoldingFireButton", 0);
		}
	}
}

::Left4Bots.AIFuncs.BotLookAt <- function (target = null, deltaPitch = 0, deltaYaw = 0)
{
	local angles = self.EyeAngles();
	local position = null;
	if (target != null)
	{
		if ((typeof target) == "instance" && target.IsValid())
			position = target.GetOrigin();
		else if ((typeof target) == "Vector")
			position = target;
	}

	local dist = 0;
	if (position != null)
	{
		local v = position - self.EyePosition();
		dist = v.Norm();
		angles = Left4Utils.VectorAngles(v);
	}

	if (deltaPitch != 0 || deltaYaw != 0)
		angles = RotateOrientation(angles, QAngle(deltaPitch, deltaYaw, 0));

	local OpenFire = Left4Utils.IsButtonForced(self, BUTTON_ATTACK);
	if (OpenFire) // allow bots fire
		NetProps.SetPropInt(ActiveWeapon, "m_releasedFireButton", 1);

	// don't smooth the camera if bot is not aiming at an entity
	if ((AimType == AI_AIM_TYPE.Shoot || AimType == AI_AIM_TYPE.Rock) && AimEnt && L4B.Settings.manual_attack_saccade_speed > 0)
	{
		local function SmoothEyeAngle(Angle, v = Vector(), tick = 1.0 / 30.0, Deg2Rad = 3.14159265359 / 180)
		{
			v.x = Angle.x;
			v.y = Angle.y;
			v.z = 0;

			// Calculate the minimum diffs
			while (v.x <= -180) v.x += 360;
			while (v.x > 180) v.x -= 360;
			while (v.y <= -180) v.y += 360;
			while (v.y > 180) v.y -= 360;

			local Pitch = Vector(v.x, 0, 0);
			local PitchDiff = Pitch.Norm();
			local Yaw = Vector(0, v.y, 0);
			local YawDiff = Yaw.Norm();

			local degrees = v.Norm();
			//calculate arc length
			local l = degrees * dist * Deg2Rad;
			// not change the eye angles within this tolerance.
			if (l <= 3)
			{
				return QAngle();
			}

			// These code is deduced based on the test results, I don't know how the Valve's code is

			local function SmoothStep(start, end, x)
			{
				x = (x - start) / (end - start);
				x = x < 0 ? 0 : (x > 1 ? 1 : x);
				return x*x*(3 - 2*x);
			}

			local deltaTime = LastAimAngles ? CurTime - LastAimTime : tick;
			local pastTime = CurTime - Aim_StartTime;

			local max = L4B.Settings.manual_attack_saccade_speed * deltaTime;
			local min = max * deltaTime;

			// gradually increase to the maximum value
			local saccade_speed = max * (pastTime * 4.0);
			if (saccade_speed > max)
				saccade_speed = max;

			// Slow down the speed when approaching the target
			local easeOut = 45;
			local t = SmoothStep(0, easeOut, YawDiff);
			local decayY = YawDiff > easeOut ? saccade_speed : saccade_speed * t + min * (1-t); // make sure the speed is not too low
			if (decayY > saccade_speed)
				decayY = saccade_speed;

			local decayP = PitchDiff > saccade_speed ? saccade_speed : PitchDiff;

			local decay = Vector(decayP, decayY, 0).Norm();
			degrees -= decay;
			// calculate arc length after rotated
			l = degrees * dist * Deg2Rad;
			// don't fire until the target is aimed
			if (l > 16 && OpenFire)
				NetProps.SetPropInt(ActiveWeapon, "m_releasedFireButton", 0);

			// Smoother when stop
			if (degrees <= L4B.Settings.manual_attack_saccade_speed * 0.001)
				return Angle;

			return QAngle(Pitch.x * decayP, Yaw.y * decayY, 0);
		}

		// keep eye angles if already rotated
		if (LastAimTime == CurTime)
			angles = LastAimAngles;
		else
		{
			// bot always look around and the eye angles always changed even we cover it
			local eyeang = !LastAimAngles ? self.EyeAngles() : LastAimAngles;
			local diff = angles - eyeang;
			angles = eyeang + SmoothEyeAngle(diff);
		}
	}

	LastAimTime = CurTime;
	LastAimAngles = angles;

	self.SnapEyeAngles(angles);
}

//...
