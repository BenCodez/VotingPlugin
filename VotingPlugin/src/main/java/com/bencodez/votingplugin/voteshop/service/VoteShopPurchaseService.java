package com.bencodez.votingplugin.voteshop.service;

import java.io.IOException;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.time.Duration;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.temporal.WeekFields;
import java.util.HashMap;
import java.util.Locale;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

import org.bukkit.Bukkit;
import org.bukkit.configuration.file.FileConfiguration;
import org.bukkit.entity.Player;

import com.bencodez.advancedcore.api.messages.PlaceholderUtils;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.simpleapi.sql.mysql.DbType;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.VoteShopPurchaseEvent;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.user.SharedMysqlCacheReconciler;
import com.bencodez.votingplugin.util.BukkitCompletionScheduler;
import com.bencodez.votingplugin.voteshop.shop.VoteShopDefinition;
import com.bencodez.votingplugin.voteshop.shop.VoteShopItem;

import lombok.Getter;
import lombok.Setter;

/**
 * Handles vote shop validation and purchases.
 */
@Getter
@Setter
public class VoteShopPurchaseService {
	private static final int PURCHASE_LOCK_STRIPES = 256;
	private static final Object[] PURCHASE_LOCKS = createPurchaseLocks();
	private static final int COMPLETION_PENDING = 0;
	private static final int COMPLETION_RUNNING = 1;
	private static final int COMPLETION_COMPENSATING = 2;
	private static final int COMPLETION_FINISHED = 3;
	/*
	 * Reset generations are persisted and compared by every backend sharing a
	 * MySQL table.  Do not derive them from a host locale: that makes Sunday- and
	 * Monday-first JVMs publish different generations for one network period.
	 * Locale.ROOT is the historic convention here, but retain the WeekFields as a
	 * constant so the network contract is explicit and cannot track JVM defaults.
	 */
	private static final WeekFields NETWORK_WEEK_FIELDS = WeekFields.of(Locale.ROOT);

	private VoteShopDefinition definition;

	private VotingPluginMain plugin;

	/**
	 * Creates the purchase service.
	 *
	 * @param plugin     the plugin
	 * @param definition the definition
	 */
	public VoteShopPurchaseService(VotingPluginMain plugin, VoteShopDefinition definition) {
		this.plugin = plugin;
		this.definition = definition;
	}

	/**
	 * Validates a purchase.
	 *
	 * @param player the player
	 * @param user   the user
	 * @param item   the item
	 * @return the result
	 */
	public VoteShopPurchaseResult validatePurchase(Player player, VotingPluginUser user, VoteShopItem item) {
		VoteShopPurchaseResult staticValidation = validateStaticPurchase(player, item);
		if (staticValidation != VoteShopPurchaseResult.SUCCESS) {
			return staticValidation;
		}
		// Shared points and limits are decided atomically by the queued reservation.
		// GUI rendering/click validation runs on Bukkit/Folia lanes and must not turn
		// an advisory precheck into a synchronous database read.
		if (usesMysqlPurchaseReservation(item)) return VoteShopPurchaseResult.SUCCESS;
		if (item.getLimit() > 0 && user.getVoteShopIdentifierLimit(item.getIdentifier()) >= item.getLimit()) {
			return VoteShopPurchaseResult.LIMIT_REACHED;
		}
		if (user.getPoints() < item.getCost()) {
			return VoteShopPurchaseResult.NOT_ENOUGH_POINTS;
		}
		return VoteShopPurchaseResult.SUCCESS;
	}

	/** Refreshes dynamic GUI validation state only when that refresh cannot block on shared MySQL. */
	public void refreshUserForPurchaseValidation(VotingPluginUser user, VoteShopItem item, boolean requested) {
		if (requested && !usesMysqlPurchaseReservation(item)) user.cache();
	}

	/** @deprecated Pass the item so limited MySQL purchases can avoid a blocking refresh. */
	@Deprecated
	public void refreshUserForPurchaseValidation(VotingPluginUser user, boolean requested) {
		refreshUserForPurchaseValidation(user, null, requested);
	}

	private VoteShopPurchaseResult validateStaticPurchase(Player player, VoteShopItem item) {
		if (!definition.isEnabled()) {
			return VoteShopPurchaseResult.SHOP_DISABLED;
		}
		if (item == null) {
			return VoteShopPurchaseResult.ITEM_NOT_FOUND;
		}
		if (item.isNotBuyable()) {
			return VoteShopPurchaseResult.NOT_BUYABLE;
		}
		if (!hasPermission(player, item.getPermission())) {
			return VoteShopPurchaseResult.NO_PERMISSION;
		}
		return VoteShopPurchaseResult.SUCCESS;
	}

	/**
	 * Executes a purchase.
	 *
	 * @param player the player
	 * @param user   the user
	 * @param item   the item
	 * @param completion gets the result on the thread of the player, after the event of a purchase
	 * @return the result
	 */
	private VoteShopPurchaseResult purchaseLocal(Player player, VotingPluginUser user, VoteShopItem item,
			Consumer<VoteShopPurchaseResult> completion) {
		if (plugin.getConfigFile().isExtraVoteShopCheck()) user.cache();
		VoteShopPurchaseResult validation = validatePurchase(player, user, item);
		if (validation != VoteShopPurchaseResult.SUCCESS) {
			runForPlayer(player, () -> completion.accept(validation), () -> { });
			return validation;
		}

		FileConfiguration shopData = plugin.getShopFile().getData();
		HashMap<String, String> placeholders = new HashMap<String, String>();
		placeholders.put("identifier", item.getIdentifierName());
		placeholders.put("points", String.valueOf(item.getCost()));
		placeholders.put("limit", String.valueOf(item.getLimit()));
		placeholders.put("shop", definition.getTitle());

		VoteShopPurchaseResult debit = debitForPurchase(user, item);
		if (debit != VoteShopPurchaseResult.SUCCESS) {
			runForPlayer(player, () -> completion.accept(debit), () -> { });
			return debit;
		}
		completePurchase(player, user, item, placeholders, shopData, completion);
		return VoteShopPurchaseResult.SUCCESS;
	}

	/**
	 * Executes a purchase and reports its result on the Bukkit thread. Shared
	 * MySQL debits run on AdvancedCore's ordered persistence executor so earlier
	 * asynchronous user writes complete before the conditional debit.
	 *
	 * @param player the player
	 * @param user the user
	 * @param item the item
	 * @param completion completion callback
	 */
	public void purchase(Player player, VotingPluginUser user, VoteShopItem item,
			Consumer<VoteShopPurchaseResult> completion) {
		if (!usesMysqlPurchaseReservation(item)) {
			purchaseLocal(player, user, item, completion);
			return;
		}
		VoteShopPurchaseResult validation = validateStaticPurchase(player, item);
		if (validation != VoteShopPurchaseResult.SUCCESS) {
			completion.accept(validation);
			return;
		}
		// Keep the loaded configuration object with the queued purchase. reloadData()
		// replaces ShopFile's FileConfiguration, so looking it up after the worker
		// or entity task runs could pair an old debit with a newly loaded reward.
		FileConfiguration shopData = plugin.getShopFile().getData();
		HashMap<String, String> placeholders = purchasePlaceholders(item);
		var pointPlaceholders = plugin.getPlaceholders();
		Consumer<Boolean> admission = pointPlaceholders == null ? null
				: pointPlaceholders.sharedPointAdmissionCompletion(UUID.fromString(user.getUUID()));
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedPurchaseDebit debit;
					boolean settled = false;
					try {
						synchronized (purchaseLock(user.getUUID())) {
							// Sample the reset window beside the conditional debit. A queued
							// persistence task may otherwise cross into a new limit period.
							debit = reserveSharedMysqlPurchase(user, item,
									limitGeneration(item, System.currentTimeMillis()));
						}
						settled = true;
					} finally {
						if (admission != null) admission.accept(settled);
					}
					if (debit.result() != VoteShopPurchaseResult.SUCCESS) {
						completePurchaseResult(player, completion, debit.result());
						return;
					}
					completeSharedMysqlPurchase(player, user, item, placeholders, shopData, completion, debit);
				} catch (RuntimeException workerFailure) {
					plugin.debug(workerFailure);
					completeFailedPurchase(player, completion);
				}
			});
		} catch (RuntimeException persistenceRejected) {
			if (admission != null) admission.accept(false);
			plugin.debug(persistenceRejected);
			completeFailedPurchase(player, completion);
		}
	}

	/**
	 * Compatibility entry point for integrations compiled against the synchronous
	 * API. Shared-MySQL purchases return {@link VoteShopPurchaseResult#PENDING}
	 * after static validation because their final debit result is asynchronous;
	 * use the callback overload when the final result is required.
	 *
	 * @deprecated use {@link #purchase(Player, VotingPluginUser, VoteShopItem, Consumer)}
	 */
	@Deprecated
	public VoteShopPurchaseResult purchase(Player player, VotingPluginUser user, VoteShopItem item) {
		if (!usesMysqlPurchaseReservation(item)) return purchaseLocal(player, user, item, ignored -> { });
		VoteShopPurchaseResult validation = validateStaticPurchase(player, item);
		if (validation != VoteShopPurchaseResult.SUCCESS) return validation;
		purchase(player, user, item, ignored -> { });
		return VoteShopPurchaseResult.PENDING;
	}

	private void completeSharedMysqlPurchase(Player player, VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders, FileConfiguration shopData,
			Consumer<VoteShopPurchaseResult> completion, SharedPurchaseDebit debit) {
		AtomicInteger state = new AtomicInteger(COMPLETION_PENDING);
		Runnable compensateBeforeClaim = () -> {
			if (!state.compareAndSet(COMPLETION_PENDING, COMPLETION_COMPENSATING)) return;
			scheduleSharedMysqlCompensation(player, user, completion, debit);
		};
		try {
			/*
			 * The first entity callback is only a nonblocking scheduling gate. Keeping
			 * the durable row PENDING until it starts lets recovery refund a debit when
			 * the entity scheduler never accepts work. The JDBC claim then runs off the
			 * entity lane, and only a successful durable claim schedules the actual
			 * reward callback. BukkitCompletionScheduler retains that entity/global
			 * fallback behavior on Folia and safely uses Bukkit scheduling when Folia
			 * support is absent.
			 */
			runPurchaseEntityTask(player, () -> {
				if (!state.compareAndSet(COMPLETION_PENDING, COMPLETION_RUNNING)) return;
				try {
					claimSharedMysqlPurchaseAsync(debit).whenComplete((claim, failure) -> {
						if (failure != null || requiresCompensation(claim)) {
							if (state.compareAndSet(COMPLETION_RUNNING, COMPLETION_COMPENSATING)) {
								// runTaskAsynchronously may reject before returning its future.
								// CompletableFuture then invokes this callback inline on the
								// entity lane, so compensation must be admitted through its own
								// off-thread scheduling path instead of doing JDBC here.
								scheduleSharedMysqlCompensation(player, user, completion, debit);
							}
							return;
						}
						state.compareAndSet(COMPLETION_RUNNING, COMPLETION_FINISHED);
						scheduleClaimedReward(player, user, item, placeholders, shopData, completion, debit);
					});
				} catch (RuntimeException claimSchedulingFailure) {
					if (state.compareAndSet(COMPLETION_RUNNING, COMPLETION_COMPENSATING)) {
						scheduleSharedMysqlCompensation(player, user, completion, debit);
					}
					plugin.debug(claimSchedulingFailure);
				}
			}, compensateBeforeClaim);
		} catch (RuntimeException schedulingFailure) {
			compensateBeforeClaim.run();
			plugin.debug(schedulingFailure);
		}
	}

	static boolean requiresCompensation(SharedMysqlPurchaseJournal.ClaimOutcome claim) {
		// The local reward callback has not started yet, so both a rejected claim
		// and an unconfirmed claim are safe to fence and refund.
		return claim != SharedMysqlPurchaseJournal.ClaimOutcome.CLAIMED;
	}

	void scheduleClaimedReward(Player player, VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders, FileConfiguration shopData,
			Consumer<VoteShopPurchaseResult> completion, SharedPurchaseDebit debit) {
		AtomicInteger state = new AtomicInteger(COMPLETION_PENDING);
		Runnable rejectBeforeStart = () -> {
			if (state.compareAndSet(COMPLETION_PENDING, COMPLETION_COMPENSATING)) {
				scheduleSharedMysqlCompensation(player, user, completion, debit);
			}
		};
		try {
			runPurchaseEntityTask(player, () -> {
				if (plugin.getBukkitScheduler().getFoliaLib() == null && !player.isOnline()) {
					rejectBeforeStart.run();
					return;
				}
				if (!state.compareAndSet(COMPLETION_PENDING, COMPLETION_RUNNING)) return;
				CompletionStage<Void> rewardCompletion;
				try {
					rewardCompletion = givePurchaseRewardAsync(user, item, placeholders, shopData);
				} catch (RuntimeException | Error rewardFailure) {
					state.set(COMPLETION_FINISHED);
					logClaimedRewardSchedulingFailure(debit);
					completeClaimedRewardFailure(completion);
					throw rewardFailure;
				}
				if (rewardCompletion == null) {
					state.set(COMPLETION_FINISHED);
					logClaimedRewardSchedulingFailure(debit);
					completeClaimedRewardFailure(completion);
					return;
				}
				rewardCompletion.whenComplete((ignored, rewardFailure) -> {
					if (rewardFailure != null) {
						state.set(COMPLETION_FINISHED);
						logClaimedRewardSchedulingFailure(debit);
						plugin.debug(rewardFailure);
						completeClaimedRewardFailure(player, completion);
						return;
					}
					finishClaimedReward(player, user, item, placeholders, completion, debit, state);
				});
			}, rejectBeforeStart);
		} catch (RuntimeException schedulingFailure) {
			rejectBeforeStart.run();
			plugin.debug(schedulingFailure);
		}
	}

	private CompletionStage<Void> givePurchaseRewardAsync(VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders, FileConfiguration shopData) {
		plugin.getLogger().info("VoteShop: " + user.getPlayerName() + "/" + user.getUUID() + " bought "
				+ item.getIdentifier() + " for " + item.getCost());
		RewardOptions options = new RewardOptions().setOnline(true).setPlaceholders(placeholders);
		// A claimed purchase cannot treat a legacy synchronous injection exception as
		// successful. The purchase journal remains the durable reconciliation record;
		// this consumer selects AdvancedCore's strict failure-propagation path without
		// attempting an unsafe automatic replay of external reward side effects.
		options.setAsyncReplayCheckpointConsumer(ignored -> { });
		return plugin.getRewardHandler().giveRewardAsync(user, shopData, item.getRewardsPath(),
				options);
	}

	private void finishClaimedReward(Player player, VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders, Consumer<VoteShopPurchaseResult> completion,
			SharedPurchaseDebit debit, AtomicInteger state) {
		Runnable rejected = () -> {
			if (!state.compareAndSet(COMPLETION_RUNNING, COMPLETION_FINISHED)) return;
			// The reward stage already completed. Entity retirement may suppress the
			// best-effort message/event, but it must not strand the durable purchase.
			scheduleSharedMysqlSettlement(player, completion, debit);
		};
		try {
			runPurchaseEntityTask(player, () -> {
				if (!state.compareAndSet(COMPLETION_RUNNING, COMPLETION_FINISHED)) return;
				try {
					completePurchasePresentation(player, user, item, placeholders);
				} catch (RuntimeException | Error presentationFailure) {
					plugin.getLogger().warning("VoteShop reward completed, but its player presentation failed");
					plugin.debug(presentationFailure);
					throw presentationFailure;
				} finally {
					scheduleSharedMysqlSettlement(player, completion, debit);
				}
			}, rejected);
		} catch (RuntimeException schedulingFailure) {
			rejected.run();
			plugin.debug(schedulingFailure);
		}
	}

	private void scheduleSharedMysqlSettlement(Player player, Consumer<VoteShopPurchaseResult> completion,
			SharedPurchaseDebit debit) {
		try {
			plugin.getTimer().execute(() -> settleSharedMysqlPurchase(player, completion, debit));
		} catch (RuntimeException schedulingFailure) {
			plugin.debug(schedulingFailure);
			try {
				plugin.getBukkitScheduler().runTaskAsynchronously(plugin,
						() -> settleSharedMysqlPurchase(player, completion, debit));
			} catch (RuntimeException asyncSchedulingFailure) {
				plugin.debug(asyncSchedulingFailure);
				completeClaimedRewardFailure(player, completion);
			}
		}
	}

	private void logClaimedRewardSchedulingFailure(SharedPurchaseDebit debit) {
		plugin.getLogger().severe("Shared MySQL vote shop purchase " + debit.purchaseId()
				+ " was claimed but its reward callback did not complete; retaining it for reconciliation");
	}

	/**
	 * Folia provides the entity-retirement signal that decides whether a durable
	 * reservation must be compensated. Preserve that lifecycle when it is
	 * available, but route legacy Bukkit/Paper through the safe entity/global
	 * completion scheduler instead of dereferencing a missing Folia adapter.
	 */
	private void runPurchaseEntityTask(Player player, Runnable task, Runnable rejected) {
		if (plugin.getBukkitScheduler().getFoliaLib() == null) {
			BukkitCompletionScheduler.run(plugin, player, task, rejected);
			return;
		}
		CompletableFuture<?> result = plugin.getBukkitScheduler().getFoliaLib().getImpl()
				.runAtEntityWithFallback(player, ignored -> task.run(), rejected);
		result.whenComplete((status, failure) -> {
			if (failure != null || !BukkitCompletionScheduler.isSuccessfulEntityTaskResult(status)) rejected.run();
		});
	}

	private void compensateSharedMysqlPurchase(Player player, VotingPluginUser user,
			Consumer<VoteShopPurchaseResult> completion, SharedPurchaseDebit debit) {
		try {
			// The local state CAS proves that neither reward callback can start. Persist
			// that fence before relying on either remaining scheduler; otherwise a task
			// accepted by the persistence executor could be lost with HOOK_STARTED
			// still charged and outside automatic recovery.
			if (!debit.journal().markCompensating(debit.purchaseId())) {
				// A terminal row may have been handled by recovery already. Do not
				// enqueue another scheduler task when this invocation did not obtain
				// the durable compensation fence.
				completeFailedPurchase(player, completion);
				return;
			}
		} catch (SQLException markerFailure) {
			rememberPendingCompensationMarker(plugin, debit.purchaseId());
			plugin.getLogger().severe("Unable to mark an incomplete vote shop purchase for compensation: "
					+ markerFailure.getClass().getSimpleName());
			plugin.debug(markerFailure);
			completeFailedPurchase(player, completion);
			return;
		}
		// This method only runs on a persistence worker or Bukkit's independent
		// async fallback, so completing the fenced refund here cannot block an
		// entity lane and needs no second executor admission.
		refundCompensatingMysqlDebit(user, debit);
		completePurchaseResult(player, completion, VoteShopPurchaseResult.FAILED);
	}

	private void scheduleSharedMysqlCompensation(Player player, VotingPluginUser user,
			Consumer<VoteShopPurchaseResult> completion, SharedPurchaseDebit debit) {
		Runnable compensation = () -> compensateSharedMysqlPurchase(player, user, completion, debit);
		try {
			plugin.getTimer().execute(compensation);
		} catch (RuntimeException persistenceRejected) {
			plugin.debug(persistenceRejected);
			try {
				plugin.getBukkitScheduler().runTaskAsynchronously(plugin, compensation);
			} catch (RuntimeException asyncRejected) {
				plugin.debug(asyncRejected);
				// Both lifecycle executors are unavailable. Preserve local durable
				// proof that the reward callback never started so startup recovery can
				// safely move the otherwise ambiguous HOOK_STARTED row to compensation.
				rememberPendingCompensationMarker(plugin, debit.purchaseId());
				completeFailedPurchase(player, completion);
			}
		}
	}

	private void completeFailedPurchase(Player player, Consumer<VoteShopPurchaseResult> completion) {
		completePurchaseResult(player, completion, VoteShopPurchaseResult.FAILED);
	}

	private void completeClaimedRewardFailure(Consumer<VoteShopPurchaseResult> completion) {
		try {
			completion.accept(VoteShopPurchaseResult.RECONCILIATION_REQUIRED);
		} catch (RuntimeException completionFailure) {
			plugin.debug(completionFailure);
		}
	}

	private void completeClaimedRewardFailure(Player player,
			Consumer<VoteShopPurchaseResult> completion) {
		completePurchaseResult(player, completion, VoteShopPurchaseResult.RECONCILIATION_REQUIRED);
	}

	private void refundCompensatingMysqlDebit(VotingPluginUser user, SharedPurchaseDebit debit) {
		var publication = plugin.getPlaceholders();
		UUID uuid = publication == null ? null : UUID.fromString(user.getUUID());
		if (publication != null) publication.beginSharedPointDebit(uuid);
		boolean known = false;
		try {
			debit.journal().refundCompensatingReward(debit.purchaseId());
			known = true;
		} catch (SQLException failure) {
			known = failure instanceof SharedMysqlPurchaseJournal.PreparationFailure;
			// A commit/confirmation failure is indeterminate: the refund transaction
			// may have committed even though this worker could not observe its terminal
			// journal state. Drop the affected snapshots before any later cache dump so
			// a stale debit cannot overwrite a durable refund. Recovery will reconcile
			// the journal state if the transaction did not commit.
			plugin.getLogger().severe("Unable to refund an incomplete vote shop purchase: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
		} finally {
			try {
				refreshPurchaseCache(user, debit.pointsColumn(), debit.limitColumn());
			} finally {
				if (publication != null) publication.finishSharedPointDebit(uuid, known, false);
			}
		}
	}

	private void settleSharedMysqlPurchase(Player player, Consumer<VoteShopPurchaseResult> completion,
			SharedPurchaseDebit debit) {
		if (completeSharedMysqlPurchase(debit)) completeSuccessfulPurchase(player, completion);
		else completeClaimedRewardFailure(player, completion);
	}

	private void completeSuccessfulPurchase(Player player, Consumer<VoteShopPurchaseResult> completion) {
		completePurchaseResult(player, completion, VoteShopPurchaseResult.SUCCESS);
	}

	private void completePurchaseResult(Player player, Consumer<VoteShopPurchaseResult> completion,
			VoteShopPurchaseResult result) {
		try {
			BukkitCompletionScheduler.run(plugin, player, () -> completion.accept(result),
					() -> { },
					() -> plugin.getLogger().warning(
							"Unable to publish vote shop result because the player scheduler stopped"));
		} catch (RuntimeException completionFailure) {
			plugin.debug(completionFailure);
		}
	}

	/**
	 * Gives the rewards of an item without a purchase: no points are taken and no limit is counted. A player who is
	 * offline gets them on the next join.
	 *
	 * @param user the user
	 * @param item the item
	 * @return false if the item has no rewards
	 */
	public boolean giveRewards(VotingPluginUser user, VoteShopItem item) {
		FileConfiguration shopData = plugin.getShopFile().getData();
		if (!plugin.getRewardHandler().hasRewards(shopData, item.getRewardsPath())) {
			return false;
		}
		plugin.getRewardHandler().giveReward(user, shopData, item.getRewardsPath(),
				new RewardOptions().setPlaceholders(purchasePlaceholders(item)));
		return true;
	}

	private HashMap<String, String> purchasePlaceholders(VoteShopItem item) {
		HashMap<String, String> placeholders = new HashMap<String, String>();
		placeholders.put("identifier", item.getIdentifierName());
		placeholders.put("points", String.valueOf(item.getCost()));
		placeholders.put("limit", String.valueOf(item.getLimit()));
		placeholders.put("shop", definition.getTitle());
		return placeholders;
	}

	private void completePurchase(Player player, VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders, FileConfiguration shopData,
			Consumer<VoteShopPurchaseResult> completion) {
		plugin.getLogger().info("VoteShop: " + user.getPlayerName() + "/" + user.getUUID() + " bought "
				+ item.getIdentifier() + " for " + item.getCost());
		plugin.getRewardHandler().giveReward(user, shopData, item.getRewardsPath(),
				new RewardOptions().setOnline(true).setPlaceholders(placeholders));
		// Somebody who has just left gets no menu any more, but other plugins still hear of the purchase.
		runForPlayer(player, () -> {
			completePurchasePresentation(player, user, item, placeholders);
			completion.accept(VoteShopPurchaseResult.SUCCESS);
		}, () -> completePurchasePresentation(player, user, item, placeholders));
	}

	/** Commands and menu clicks run asynchronously, but menus and the purchase event need the thread of the player. */
	private void runForPlayer(Player player, Runnable task, Runnable playerHasLeft) {
		var foliaLib = plugin.getBukkitScheduler().getFoliaLib();
		// On Folia another region's thread is a server thread too, but not the one of this player.
		if (foliaLib == null ? Bukkit.isPrimaryThread() : foliaLib.getImpl().isOwnedByCurrentRegion(player)) {
			task.run();
			return;
		}
		// Paper still runs the task of a player who left before the next tick.
		Runnable checked = () -> (player.isOnline() ? task : playerHasLeft).run();
		BukkitCompletionScheduler.run(plugin, player, checked, playerHasLeft, () -> plugin.getLogger()
				.warning("Unable to report a vote shop purchase because the schedulers have stopped"));
	}

	private void completePurchasePresentation(Player player, VotingPluginUser user, VoteShopItem item,
			HashMap<String, String> placeholders) {
		String purchaseMessage = item.getPurchaseMessage();
		if (purchaseMessage == null || purchaseMessage.isEmpty()) {
			purchaseMessage = plugin.getConfigFile().getFormatShopPurchaseMsg();
		}
		user.sendMessage(PlaceholderUtils.replacePlaceHolder(purchaseMessage, placeholders));

		VoteShopPurchaseEvent purchaseEvent = new VoteShopPurchaseEvent(player.getUniqueId(), player.getName(), user,
				item.getIdentifier(), item.getCost(), false);
		Bukkit.getPluginManager().callEvent(purchaseEvent);
	}

	VoteShopPurchaseResult debitForPurchase(VotingPluginUser user, VoteShopItem item) {
		synchronized (purchaseLock(user.getUUID())) {
			if (usesSharedMysqlPoints()) {
				return debitSharedMysql(user, item);
			}
			if (item.getLimit() > 0 && user.getVoteShopIdentifierLimit(item.getIdentifier()) >= item.getLimit()) {
				return VoteShopPurchaseResult.LIMIT_REACHED;
			}
			if (!user.removePoints(item.getCost(), true)) {
				return VoteShopPurchaseResult.NOT_ENOUGH_POINTS;
			}
			if (item.getLimit() > 0) {
				user.setVoteShopIdentifierLimit(item.getIdentifier(),
						user.getVoteShopIdentifierLimit(item.getIdentifier()) + 1);
			}
			return VoteShopPurchaseResult.SUCCESS;
		}
	}

	private boolean usesSharedMysqlPoints() {
		return usesSharedMysqlPoints(plugin);
	}

	/**
	 * Every MySQL purchase must reserve its selected points column through the
	 * durable journal. Per-server balances still share a MySQL row with ordinary
	 * point writers, so queuing a legacy debit before the reward can acknowledge a
	 * purchase that has not committed and can be overwritten by a concurrent write.
	 */
	private boolean usesMysqlPurchaseReservation(VoteShopItem item) {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType());
	}

	private static boolean usesSharedMysqlPoints(VotingPluginMain plugin) {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType())
				&& !plugin.getBungeeSettings().isPerServerPoints();
	}

	/** Existing durable purchases remain recoverable after shared points are disabled. */
	static boolean canRecoverSharedMysqlPurchases(VotingPluginMain plugin) {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType());
	}

	/**
	 * Resets a shared-MySQL vote-shop limit with the durable epoch marker used by
	 * reservations. Other storage modes retain the established UserManager reset.
	 */
	public static void resetSharedMysqlLimit(VotingPluginMain plugin, String limitColumn) {
		resetSharedMysqlLimit(plugin, limitColumn, UUID.randomUUID().toString());
	}

	/** Applies a named reset at most once across all backends sharing the table. */
	public static void resetSharedMysqlLimit(VotingPluginMain plugin, String limitColumn, String resetGeneration) {
		if (!usesSharedMysqlPoints(plugin)) return;
		withSharedMysqlCacheResetFence(() -> {
			// Shared limit writes are deliberately nonqueued. Drop read snapshots
			// without dumping them, so a backend arriving after another server's reset
			// can never replay a pre-reset absolute value.
			SharedMysqlCacheReconciler.invalidateAll(plugin, limitColumn);
			try {
				MySQL table = plugin.getMysql();
				table.checkColumn(limitColumn, DataType.INTEGER);
				SharedMysqlPurchaseJournal.forTable(table).resetLimit(limitColumn, resetGeneration);
			} catch (SQLException failure) {
				plugin.getLogger().severe("Unable to atomically reset shared MySQL vote shop limit: "
						+ failure.getClass().getSimpleName());
				plugin.debug(failure);
			} finally {
				SharedMysqlCacheReconciler.invalidateAllAndRefresh(plugin, limitColumn);
			}
		});
	}

	/**
	 * Resets a MySQL limit during a per-server-points transition.  Some backends
	 * can still be using shared points, so use the purchase journal rather than
	 * UserManager's independent wipe: {@code resetLimit} locks the epoch row,
	 * wipes precisely this limit column, and publishes the new epoch in one
	 * transaction.  Reservations and refunds take that same row lock.
	 */
	public static boolean resetMysqlLimitWithPurchaseFence(VotingPluginMain plugin, String limitColumn,
			String resetGeneration) {
		if (!canRecoverSharedMysqlPurchases(plugin)) return false;
		AtomicBoolean reset = new AtomicBoolean();
		withSharedMysqlCacheResetFence(() -> {
			// Do not dump cached absolute values around the direct journal update.
			SharedMysqlCacheReconciler.invalidateAll(plugin, limitColumn);
			try {
				MySQL table = plugin.getMysql();
				table.checkColumn(limitColumn, DataType.INTEGER);
				SharedMysqlPurchaseJournal.forTable(table).resetLimit(limitColumn, resetGeneration);
				reset.set(true);
			} catch (SQLException failure) {
				plugin.getLogger().severe("Unable to atomically reset MySQL vote shop limit: "
						+ failure.getClass().getSimpleName());
				plugin.debug(failure);
			} finally {
				SharedMysqlCacheReconciler.invalidateAllAndRefresh(plugin, limitColumn);
			}
		});
		return reset.get();
	}

	static void withSharedMysqlCacheResetFence(Runnable action) {
		SharedMysqlCacheReconciler.withResetFence(action);
	}

	static void withSharedMysqlCacheDumpFence(Runnable action) {
		SharedMysqlCacheReconciler.withCacheDumpFence(action);
	}

	/** Runs bounded stale-purchase recovery from the plugin lifecycle executor. */
	public static void recoverSharedMysqlPurchases(VotingPluginMain plugin) {
		if (!canRecoverSharedMysqlPurchases(plugin)) return;
		try {
			recoverSharedMysqlPurchases(plugin, SharedMysqlPurchaseJournal.forTable(plugin.getMysql()));
		} catch (SQLException failure) {
			plugin.getLogger().severe("Unable to recover pending shared MySQL vote shop purchases: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
		}
	}

	static void recoverSharedMysqlPurchases(VotingPluginMain plugin, SharedMysqlPurchaseJournal journal)
			throws SQLException {
		retryPendingCompensationMarkers(plugin, journal);
		for (SharedMysqlPurchaseJournal.RefundedPurchase refund : journal.recoverAndCleanup(System.currentTimeMillis())) {
			SharedMysqlCacheReconciler.invalidateAndRefresh(plugin, refund.uuid(), refund.pointsColumn(),
					refund.limitColumn());
		}
	}

	VoteShopPurchaseResult debitSharedMysql(VotingPluginUser user, VoteShopItem item) {
		// This package-visible synchronous helper has no reward lifecycle to settle
		// later. Keep its conditional debit self-contained; asynchronous purchases
		// exclusively use reserveSharedMysqlPurchase() below so they can retain a
		// durable PENDING record until the reward hook is settled or refunded.
		MySQL table = plugin.getMysql();
		String pointsColumn = user.getPointsPath();
		String limitColumn = item.getLimit() > 0 ? "VoteShopLimit" + item.getIdentifier() : null;
		ensurePerServerPointsColumn(table, pointsColumn);
		drainPurchaseCache(user, pointsColumn);
		if (limitColumn != null) table.checkColumn(limitColumn, DataType.INTEGER);
		StringBuilder sql = new StringBuilder("UPDATE ").append(table.qi(table.getTableName())).append(" SET ")
				.append(table.qi(pointsColumn)).append(" = COALESCE(").append(table.qi(pointsColumn))
				.append(", 0) - ?");
		if (limitColumn != null) {
			sql.append(", ").append(table.qi(limitColumn)).append(" = COALESCE(")
					.append(table.qi(limitColumn)).append(", 0) + 1");
		}
		sql.append(" WHERE ").append(table.qi("uuid"))
				.append(table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?")
				.append(" AND COALESCE(").append(table.qi(pointsColumn)).append(", 0) >= ?");
		if (limitColumn != null) sql.append(" AND COALESCE(").append(table.qi(limitColumn)).append(", 0) < ?");

		boolean debited = false;
		try (Connection connection = requireConnection(table);
				PreparedStatement statement = connection.prepareStatement(sql.toString())) {
			statement.setInt(1, item.getCost());
			statement.setString(2, user.getUUID());
			statement.setInt(3, item.getCost());
			if (limitColumn != null) statement.setInt(4, item.getLimit());
			debited = statement.executeUpdate() == 1;
		} catch (SQLException failure) {
			// JDBC can fail after a server has applied the conditional update. Drop
			// snapshots recreated during that unknown outcome so a later cache dump
			// cannot restore the pre-debit values.
			refreshPurchaseCache(user, pointsColumn, limitColumn);
			plugin.getLogger().severe("Unable to atomically debit vote shop points: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
			return VoteShopPurchaseResult.FAILED;
		}
		if (debited) {
			// The conditional debit connection has been closed before NO_CACHE reads.
			refreshPurchaseCache(user, pointsColumn, limitColumn);
			return VoteShopPurchaseResult.SUCCESS;
		}
		return sharedMysqlFailure(user, item, limitColumn);
	}

	private static Connection requireConnection(MySQL table) throws SQLException {
		Connection connection = table.getMysql().getConnectionManager().getConnection();
		if (connection == null) throw new SQLException("Unable to acquire shared MySQL connection");
		return connection;
	}

	private SharedPurchaseDebit reserveSharedMysqlPurchase(VotingPluginUser user, VoteShopItem item,
			LimitGeneration limitGeneration) {
		var publication = plugin.getPlaceholders();
		UUID pointUuid = UUID.fromString(user.getUUID());
		if (publication != null) publication.beginSharedPointDebit(pointUuid);
		boolean known = true;
		try {
			MySQL table = plugin.getMysql();
			String pointsColumn = user.getPointsPath();
			String limitColumn = item.getLimit() > 0 ? "VoteShopLimit" + item.getIdentifier() : null;
			ensurePerServerPointsColumn(table, pointsColumn);
			drainPurchaseCache(user, pointsColumn);
			if (limitColumn != null) {
				table.checkColumn(limitColumn, DataType.INTEGER);
			}
			try {
				SharedMysqlPurchaseJournal journal = SharedMysqlPurchaseJournal.forTable(table);
				String purchaseId = UUID.randomUUID().toString();
				known = false;
				boolean reserved = journal.reserve(purchaseId, user.getUUID(), pointsColumn, limitColumn, item.getCost(), item.getLimit(),
						limitGeneration.value(), limitGeneration.expiresAt(), System.currentTimeMillis());
				known = true;
				if (reserved) {
					// reserve() returns only after its transaction and connection are closed;
					// NO_CACHE reads must not contend with its one-connection pool handle.
					refreshPurchaseCache(user, pointsColumn, limitColumn);
					return new SharedPurchaseDebit(VoteShopPurchaseResult.SUCCESS, journal, purchaseId, pointsColumn,
							limitColumn);
				}
			} catch (SQLException failure) {
				known |= failure instanceof SharedMysqlPurchaseJournal.PreparationFailure;
				// reserve() can throw after its commit acknowledgement and confirmation
				// both fail. The debit may therefore be durable even though this caller
				// reports FAILED; drop snapshots recreated during that transaction so a
				// later cache dump cannot restore the pre-reservation values.
				refreshPurchaseCache(user, pointsColumn, limitColumn);
				plugin.getLogger().severe("Unable to atomically debit vote shop points: "
						+ failure.getClass().getSimpleName());
				plugin.debug(failure);
				return new SharedPurchaseDebit(VoteShopPurchaseResult.FAILED, null, null, null, null);
			}
			refreshPurchaseCache(user, pointsColumn, limitColumn);
			return new SharedPurchaseDebit(sharedMysqlFailure(user, item, limitColumn), null, null, null, null);
		} finally {
			if (publication != null) publication.finishSharedPointDebit(pointUuid, known, false);
		}
	}

	/** The legacy cache path created server-suffixed points columns before direct SQL used them. */
	private void ensurePerServerPointsColumn(MySQL table, String pointsColumn) {
		if (plugin.getBungeeSettings().isPerServerPoints()) table.checkColumn(pointsColumn, DataType.INTEGER);
	}

	private void drainPurchaseCache(VotingPluginUser user, String pointsColumn) {
		withSharedMysqlCacheDumpFence(() -> {
			if (!user.isCached()) return;
			UserDataCache cache = user.getCache();
			if (cache == null) return;
			// removeCache() performs the queued-change flush and retirement under one
			// exclusive per-user admission. Never pre-dump while holding the cache
			// monitor; that reverses AdvancedCore's admission -> cache-monitor order.
			SharedMysqlCacheReconciler.discardOptimisticPoint(cache, pointsColumn);
			plugin.getUserManager().getDataManager().removeCache(UUID.fromString(user.getUUID()), null);
		});
	}

	private SharedMysqlPurchaseJournal.ClaimOutcome claimSharedMysqlPurchase(SharedPurchaseDebit debit) {
		try {
			return debit.journal().claimReward(debit.purchaseId(), System.currentTimeMillis());
		} catch (SQLException failure) {
			plugin.getLogger().severe("Unable to claim a pending vote shop purchase: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
			return SharedMysqlPurchaseJournal.ClaimOutcome.INDETERMINATE;
		}
	}

	private CompletableFuture<SharedMysqlPurchaseJournal.ClaimOutcome> claimSharedMysqlPurchaseAsync(
			SharedPurchaseDebit debit) {
		CompletableFuture<SharedMysqlPurchaseJournal.ClaimOutcome> result = new CompletableFuture<>();
		try {
			plugin.getBukkitScheduler().runTaskAsynchronously(plugin,
					() -> result.complete(claimSharedMysqlPurchase(debit)));
		} catch (RuntimeException schedulingFailure) {
			result.completeExceptionally(schedulingFailure);
		}
		return result;
	}

	private boolean completeSharedMysqlPurchase(SharedPurchaseDebit debit) {
		try {
			return debit.journal().complete(debit.purchaseId());
		} catch (SQLException failure) {
			// A HOOK_STARTED record is intentionally retained for reconciliation:
			// the arbitrary reward hook may already have side effects.
			plugin.getLogger().severe("Unable to settle a completed vote shop purchase: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
			return false;
		}
	}

	private VoteShopPurchaseResult sharedMysqlFailure(VotingPluginUser user, VoteShopItem item, String limitColumn) {
		if (limitColumn != null && user.getUserData().getInt(limitColumn, UserDataFetchMode.NO_CACHE) >= item.getLimit()) {
			return VoteShopPurchaseResult.LIMIT_REACHED;
		}
		return VoteShopPurchaseResult.NOT_ENOUGH_POINTS;
	}

	private void refreshPurchaseCache(VotingPluginUser user, String pointsColumn, String limitColumn) {
		// The shared-MySQL mutation already committed. Invalidate only the fields it
		// changed; adding absolute values to the cache would turn a concurrent
		// snapshot into a dirty write that can overwrite another backend's update.
		SharedMysqlCacheReconciler.invalidateAndRefresh(plugin, user.getUUID(), pointsColumn, limitColumn);
	}

	private static void rememberPendingCompensationMarker(VotingPluginMain plugin, String purchaseId) {
		if (plugin == null || purchaseId == null) return;
		try {
			compensationStore(plugin).record(purchaseId);
		} catch (IOException persistenceFailure) {
			plugin.getLogger().severe("Unable to persist a vote shop compensation marker: "
					+ persistenceFailure.getClass().getSimpleName());
			plugin.debug(persistenceFailure);
		}
	}

	private static void retryPendingCompensationMarkers(VotingPluginMain plugin,
			SharedMysqlPurchaseJournal journal) {
		SharedMysqlCompensationStore store = compensationStore(plugin);
		final java.util.List<String> pending;
		try {
			pending = store.loadBatch();
		} catch (IOException loadFailure) {
			plugin.debug(loadFailure);
			return;
		}
		for (String purchaseId : pending) {
			try {
				journal.markCompensating(purchaseId);
				store.remove(purchaseId);
			} catch (SQLException retryFailure) {
				plugin.debug(retryFailure);
			} catch (IOException removalFailure) {
				plugin.debug(removalFailure);
			}
		}
	}

	private static SharedMysqlCompensationStore compensationStore(VotingPluginMain plugin) {
		return new SharedMysqlCompensationStore(plugin.getDataFolder().toPath());
	}

	private LimitGeneration limitGeneration(VoteShopItem item, long nowMillis) {
		if (item.getLimit() <= 0) return LimitGeneration.NONE;
		return limitGeneration(plugin, item.getIdentifier(), nowMillis);
	}

	/** Stable identifier shared by every backend processing the same reset period. */
	public static String currentLimitGenerationId(VotingPluginMain plugin, String identifier) {
		return limitGeneration(plugin, identifier, System.currentTimeMillis()).value();
	}

	private static LimitGeneration limitGeneration(VotingPluginMain plugin, String identifier, long nowMillis) {
		boolean daily = plugin.getShopFile().getVoteShopResetDaily(identifier);
		boolean weekly = plugin.getShopFile().getVoteShopResetWeekly(identifier);
		boolean monthly = plugin.getShopFile().getVoteShopResetMonthly(identifier);
		ZoneId timeZone = configuredTimeZone(plugin);
		int hourOffset = plugin.getOptions().getTimeHourOffSet();
		LocalDateTime current = networkCurrentTime(nowMillis, timeZone, hourOffset);
		return limitGeneration(current, nowMillis, daily, weekly, monthly,
				plugin.getOptions().getTimeWeekOffSet(), timeZone, hourOffset);
	}

	private static ZoneId configuredTimeZone(VotingPluginMain plugin) {
		return networkTimeZone(plugin.getOptions().getTimeZone());
	}

	static ZoneId networkTimeZone(String configured) {
		if (configured == null || configured.isBlank()) return ZoneId.of("UTC");
		try {
			return ZoneId.of(configured);
		} catch (RuntimeException invalidZone) {
			return ZoneId.of("UTC");
		}
	}

	static LocalDateTime networkCurrentTime(long nowMillis, ZoneId timeZone, int hourOffset) {
		return LocalDateTime.ofInstant(Instant.ofEpochMilli(nowMillis), timeZone).plusHours(hourOffset);
	}

	static LimitGeneration limitGeneration(LocalDateTime current, long nowMillis, boolean daily, boolean weekly,
			boolean monthly, int weekOffset) {
		return limitGeneration(current, nowMillis, daily, weekly, monthly, weekOffset, ZoneId.of("UTC"), 0);
	}

	private static LimitGeneration limitGeneration(LocalDateTime current, long nowMillis, boolean daily, boolean weekly,
			boolean monthly, int weekOffset, ZoneId timeZone, int hourOffset) {
		if (!daily && !weekly && !monthly) return LimitGeneration.NONE;
		LocalDateTime next = null;
		StringBuilder generation = new StringBuilder();
		if (daily) {
			next = current.toLocalDate().plusDays(1).atStartOfDay();
			generation.append("D:").append(current.toLocalDate());
		}
		if (weekly) {
			LocalDateTime weekBoundary = current.toLocalDate().plusDays(1).atStartOfDay();
			int week = networkWeekNumber(current, weekOffset);
			while (networkWeekNumber(weekBoundary, weekOffset) == week) {
				weekBoundary = weekBoundary.plusDays(1);
			}
			if (next == null || weekBoundary.isBefore(next)) next = weekBoundary;
			if (generation.length() > 0) generation.append('|');
			generation.append(weeklyGenerationId(current, weekOffset));
		}
		if (monthly) {
			LocalDateTime monthBoundary = current.toLocalDate().withDayOfMonth(1).plusMonths(1).atStartOfDay();
			if (next == null || monthBoundary.isBefore(next)) next = monthBoundary;
			if (generation.length() > 0) generation.append('|');
			generation.append("M:").append(current.getYear()).append('-').append(current.getMonthValue());
		}
		long expiresAt = next.minusHours(hourOffset).atZone(timeZone).toInstant().toEpochMilli();
		if (expiresAt <= nowMillis) expiresAt = nowMillis + Math.max(1L, Duration.between(current, next).toMillis());
		return new LimitGeneration(generation.toString(), expiresAt);
	}

	static String weeklyGenerationId(LocalDateTime current, int weekOffset) {
		LocalDateTime weekTime = current.plusDays(weekOffset);
		return "W:" + weekTime.get(NETWORK_WEEK_FIELDS.weekBasedYear()) + '-'
				+ weekTime.get(NETWORK_WEEK_FIELDS.weekOfWeekBasedYear());
	}

	private static int networkWeekNumber(LocalDateTime time, int weekOffset) {
		return time.plusDays(weekOffset).get(NETWORK_WEEK_FIELDS.weekOfWeekBasedYear());
	}

	record SharedPurchaseDebit(VoteShopPurchaseResult result, SharedMysqlPurchaseJournal journal,
			String purchaseId, String pointsColumn, String limitColumn) {
	}

	record LimitGeneration(String value, long expiresAt) {
		private static final LimitGeneration NONE = new LimitGeneration(
				SharedMysqlPurchaseJournal.NO_LIMIT_RESET_GENERATION, 0L);
	}

	Object purchaseLock(String uuid) {
		return PURCHASE_LOCKS[(uuid == null ? 0 : uuid.hashCode()) & (PURCHASE_LOCK_STRIPES - 1)];
	}

	private static Object[] createPurchaseLocks() {
		Object[] locks = new Object[PURCHASE_LOCK_STRIPES];
		for (int i = 0; i < locks.length; i++) {
			locks[i] = new Object();
		}
		return locks;
	}

	/**
	 * Checks permission support including inverse permissions with !.
	 *
	 * @param player     the player
	 * @param permission the permission
	 * @return true if allowed
	 */
	public boolean hasPermission(Player player, String permission) {
		if (permission == null || permission.isEmpty()) {
			return true;
		}
		if (permission.startsWith("!")) {
			String parsed = PlaceholderUtils.replacePlaceHolders(player, permission.substring(1));
			return !player.hasPermission(parsed);
		}
		String parsed = PlaceholderUtils.replacePlaceHolders(player, permission);
		return player.hasPermission(parsed);
	}

	/**
	 * Sends a failure message for a purchase result.
	 *
	 * @param player the player
	 * @param user   the user
	 * @param item   the item
	 * @param result the result
	 */
	public void sendFailureMessage(Player player, VotingPluginUser user, VoteShopItem item,
			VoteShopPurchaseResult result) {
		if (result == VoteShopPurchaseResult.SHOP_DISABLED) {
			player.sendMessage(com.bencodez.simpleapi.messages.MessageAPI.colorize("&cVote shop disabled"));
			return;
		}
		if (result == VoteShopPurchaseResult.FAILED) {
			player.sendMessage(com.bencodez.simpleapi.messages.MessageAPI.colorize(
					"&cUnable to complete this purchase; please try again."));
			return;
		}
		if (result == VoteShopPurchaseResult.RECONCILIATION_REQUIRED) {
			player.sendMessage(com.bencodez.simpleapi.messages.MessageAPI.colorize(
					"&cThis purchase requires administrator review; do not retry it."));
			return;
		}
		if (result == VoteShopPurchaseResult.LIMIT_REACHED) {
			user.sendMessage(definition.getLimitReachedMessage());
			return;
		}

		if (result == VoteShopPurchaseResult.NOT_ENOUGH_POINTS) {
			HashMap<String, String> placeholders = new HashMap<String, String>();
			placeholders.put("identifier", item == null ? "" : item.getIdentifierName());
			placeholders.put("points", item == null ? "0" : String.valueOf(item.getCost()));
			placeholders.put("limit", item == null ? "-1" : String.valueOf(item.getLimit()));
			placeholders.put("shop", definition.getTitle());
			user.sendMessage(
					PlaceholderUtils.replacePlaceHolder(plugin.getConfigFile().getFormatShopFailedMsg(), placeholders));
			return;
		}

		if (result == VoteShopPurchaseResult.NOT_BUYABLE) {
			user.sendMessage(plugin.getConfigFile().getFormatShopNotPurchasable());
		}
	}
}
