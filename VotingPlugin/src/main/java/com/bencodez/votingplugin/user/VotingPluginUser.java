package com.bencodez.votingplugin.user;

import java.text.SimpleDateFormat;
import java.sql.SQLException;
import java.time.Duration;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.OptionalInt;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.BiConsumer;
import java.util.function.Consumer;
import java.util.stream.Collectors;

import org.bukkit.Bukkit;
import org.bukkit.entity.Player;

import com.bencodez.advancedcore.api.messages.PlaceholderUtils;
import com.bencodez.advancedcore.api.misc.MiscUtils;
import com.bencodez.advancedcore.api.rewards.RewardBuilder;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.simpleapi.messages.MessageAPI;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.simpleapi.time.ParsedDuration;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.placeholders.PlaceHolders;
import com.bencodez.votingplugin.events.PlayerReceivePointsEvent;
import com.bencodez.votingplugin.events.PlayerSpecialRewardEvent;
import com.bencodez.votingplugin.events.PlayerVoteEvent;
import com.bencodez.votingplugin.events.SpecialRewardType;
import com.bencodez.votingplugin.proxy.VoteTotalsSnapshot;
import com.bencodez.votingplugin.topvoter.TopVoter;
import com.bencodez.votingplugin.topvoter.TopVoterPlayer;
import com.bencodez.votingplugin.util.BukkitCompletionScheduler;
import com.bencodez.votingplugin.votesites.NextSite;
import com.bencodez.votingplugin.votesites.VoteSite;

/**
 * The Class VotingPluginUser. This class represents a user in the VotingPlugin
 * system. It extends the AdvancedCoreUser class and provides additional
 * functionality specific to the VotingPlugin.
 */
public class VotingPluginUser extends com.bencodez.advancedcore.api.user.AdvancedCoreUser {
	private static final int BULK_POINT_BATCH_SIZE = 64;
	/** Durable record of an offline reward batch not yet fully confirmed. */
	private static final String OFFLINE_VOTES_REWARD_PENDING_KEY = "OfflineVotesRewardPending";
	/** An in-process fence against reconciling a still-executing reward chain. */
	private static final ConcurrentMap<String, CompletableFuture<Void>> IN_FLIGHT_OFFLINE_VOTE_REWARDS = new ConcurrentHashMap<>();
	private static boolean offlineVoteBulkClearActive;


	/** Exclude new local replay admissions without holding a monitor during storage work. */
	static void beginOfflineVoteBulkClear() {
		synchronized (IN_FLIGHT_OFFLINE_VOTE_REWARDS) {
			if (offlineVoteBulkClearActive || !IN_FLIGHT_OFFLINE_VOTE_REWARDS.isEmpty()) {
				throw new IllegalStateException("Offline vote replay or another bulk clear is active");
			}
			offlineVoteBulkClearActive = true;
		}
	}

	static void endOfflineVoteBulkClear() {
		synchronized (IN_FLIGHT_OFFLINE_VOTE_REWARDS) {
			offlineVoteBulkClearActive = false;
		}
	}

	private static final ConcurrentMap<ReplayPointKey, CompletableFuture<Integer>> IN_FLIGHT_POINT_REPLAYS =
			new ConcurrentHashMap<>();

	/** The plugin instance. */
	private VotingPluginMain plugin;

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin the plugin instance
	 * @param user   the AdvancedCoreUser instance
	 */
	public VotingPluginUser(VotingPluginMain plugin, AdvancedCoreUser user) {
		super(plugin, user);
		this.plugin = plugin;
	}

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin the plugin instance
	 * @param player the player instance
	 * @deprecated Use {@link #VotingPluginUser(VotingPluginMain, AdvancedCoreUser)}
	 *             instead.
	 */
	@Deprecated
	public VotingPluginUser(VotingPluginMain plugin, Player player) {
		super(plugin, player);
		this.plugin = plugin;
	}

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin     the plugin instance
	 * @param playerName the player name
	 * @deprecated Use {@link #VotingPluginUser(VotingPluginMain, AdvancedCoreUser)}
	 *             instead.
	 */
	@Deprecated
	public VotingPluginUser(VotingPluginMain plugin, String playerName) {
		super(plugin, playerName);
		this.plugin = plugin;
	}

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin the plugin instance
	 * @param uuid   the UUID of the player
	 * @deprecated Use {@link #VotingPluginUser(VotingPluginMain, AdvancedCoreUser)}
	 *             instead.
	 */
	@Deprecated
	public VotingPluginUser(VotingPluginMain plugin, UUID uuid) {
		super(plugin, uuid);
		this.plugin = plugin;
	}

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin   the plugin instance
	 * @param uuid     the UUID of the player
	 * @param loadName whether to load the player name
	 * @deprecated Use {@link #VotingPluginUser(VotingPluginMain, AdvancedCoreUser)}
	 *             instead.
	 */
	@Deprecated
	public VotingPluginUser(VotingPluginMain plugin, UUID uuid, boolean loadName) {
		super(plugin, uuid, loadName);
		this.plugin = plugin;
	}

	/**
	 * Instantiates a new VotingPluginUser.
	 *
	 * @param plugin     the plugin instance
	 * @param uuid       the UUID of the player
	 * @param playerName the player name
	 * @deprecated Use {@link #VotingPluginUser(VotingPluginMain, AdvancedCoreUser)}
	 *             instead.
	 */
	@Deprecated
	public VotingPluginUser(VotingPluginMain plugin, UUID uuid, String playerName) {
		super(plugin, uuid, playerName);
		this.plugin = plugin;
	}

	/**
	 * Adds one to the all-time total votes.
	 */
	public void addAllTimeTotal() {
		setAllTimeTotal(getAllTimeTotal() + 1);
	}

	/**
	 * Adds one to the daily vote streak.
	 */
	@Deprecated
	public void addDayVoteStreak() {
		setDayVoteStreak(getDayVoteStreak() + 1);
	}

	/**
	 * Adds one to the monthly total votes.
	 */
	public void addMonthTotal() {
		setMonthTotal(getMonthTotal() + 1);
	}

	/**
	 * Adds one to the monthly vote streak.
	 */
	@Deprecated
	public void addMonthVoteStreak() {
		setMonthVoteStreak(getMonthVoteStreak() + 1);
	}

	/**
	 * Adds an offline vote for the specified vote site.
	 *
	 * @param voteSiteName the name of the vote site
	 */
	public void addOfflineVote(String voteSiteName) {
		ArrayList<String> offlineVotes = getOfflineVotes();
		offlineVotes.add(voteSiteName);
		setOfflineVotes(offlineVotes);
	}

	/**
	 * Adds points to the user based on the configuration.
	 */
	public void addPoints() {
		int points = plugin.getConfigFile().getPointsOnVote();
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		boolean mysqlPoints = sharedPoints.usesMysqlPointMutations();
		int limit = plugin.getConfigFile().getLimitVotePoints();
		if (!mysqlPoints && points != 0 && limit > 0) {
			addCappedLocalVotePoints(points, limit);
			return;
		}
		if (mysqlPoints && points != 0 && limit > 0) {
			// Keep the receive hook semantics of addPoints(int, boolean), while
			// accepting the addition and upper bound as one persistence task.
			PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, points);
			Bukkit.getPluginManager().callEvent(event);
			if (!event.isCancelled()) {
				sharedPoints.addAndCap(this, event.getPoints(), limit, true);
			} else {
				sharedPoints.cap(this, limit, true);
			}
			return;
		}
		if (points != 0) {
			// Vote processing runs on the server lane. Shared MySQL arithmetic must
			// use the lifecycle persistence executor instead of blocking a tick on
			// connection acquisition and the committed-balance read.
			addPoints(points, mysqlPoints);
		}
		if (limit > 0) {
			if (mysqlPoints) {
				sharedPoints.cap(this, limit, true);
			} else if (getPoints() > limit) {
				setPoints(limit);
			}
		}
	}

	// A cache read after setPoints can still see the old balance. Never publish
	// the uncapped value while waiting for that write to become visible.
	private synchronized void addCappedLocalVotePoints(int points, int limit) {
		PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, points);
		Bukkit.getPluginManager().callEvent(event);
		int balance = getPoints();
		if (event.isCancelled()) {
			if (balance > limit) setPoints(limit);
			return;
		}
		long total = (long) balance + event.getPoints();
		setPoints((int) Math.max(Integer.MIN_VALUE, Math.min(total, limit)), false);
	}

	/**
	 * Adds the specified number of points to the user.
	 *
	 * @param value the number of points to add
	 * @return the current total points
	 */
	public int addPoints(int value) {
		return addPoints(value, false);
	}

	/**
	 * Adds the specified number of points to the user, optionally asynchronously.
	 * MySQL mutations from platform-owned threads are always deferred; the return
	 * value is predicted in that case. Use the storage-aware completion API for
	 * a confirmed committed balance. Worker-thread synchronous calls still wait
	 * for the mutation and authoritative cache refill.
	 *
	 * @param value the number of points to add
	 * @param async whether to add the points asynchronously
	 * @return the current total points
	 */
	public synchronized int addPoints(int value, boolean async) {
		PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value);
		Bukkit.getPluginManager().callEvent(event);

		if (event.isCancelled()) {
			return getPoints();
		}
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) {
			// Platform-owned callers use the existing asynchronous contract; JDBC and
			// authoritative snapshot publication must finish on the storage worker.
			boolean defer = deferMysqlPointMutation();
			return sharedPoints.add(this, event.getPoints(), async || defer, !async && defer);
		}
		int newTotal = getPoints() + event.getPoints();
		setPoints(newTotal, async);
		return newTotal;
	}

	/**
	 * Keeps ordinary storage writes synchronous while moving shared-MySQL atomic
	 * arithmetic onto the persistence executor.
	 */
	public int addPointsStorageAware(int value) {
		return addPoints(value, new SharedMysqlPointMutator(plugin).usesMysqlPointMutations());
	}

	/**
	 * Adds points and completes with the committed total. Shared-MySQL work runs on
	 * the persistence executor; ordinary storage preserves its synchronous write.
	 * The returned stage never reports a predicted shared-MySQL value.
	 *
	 * @param value point delta
	 * @return committed point total, or an exceptional stage when persistence fails
	 */
	public synchronized CompletionStage<Integer> addPointsStorageAwareAsync(int value) {
		return addPointsStorageAwareAsync(value, null);
	}

	/**
	 * Adds points and completes with the committed total, optionally binding the
	 * addition to a durable operation id supplied by a retryable reward stage.
	 * Callers without a stable id retain the historical behavior.
	 *
	 * @param value point delta
	 * @param operationId stable id for a retry of the same logical addition, or null
	 * @return committed point total, or an exceptional stage when persistence fails
	 */
	public synchronized CompletionStage<Integer> addPointsStorageAwareAsync(int value, String operationId) {
		if (!new SharedMysqlPointMutator(plugin).usesMysqlPointMutations()) return addPointsStorageAwareAsyncUnfenced(value, operationId);
		var placeholders = plugin.getPlaceholders();
		if (placeholders == null) return addPointsStorageAwareAsyncUnfenced(value, operationId);
		UUID uuid = UUID.fromString(getUUID());
		String column = getPointsPath();
		placeholders.beginSharedPointDebit(uuid);
		var finished = new java.util.concurrent.atomic.AtomicBoolean();
		java.util.function.BiConsumer<Integer, Throwable> finish = (total, failure) -> {
			if (!finished.compareAndSet(false, true)) return;
			boolean known = failure == null || failure instanceof java.util.concurrent.RejectedExecutionException
					|| failure instanceof PointAdditionNotStartedException;
			var caches = plugin.getUserManager().getDataManager().getUserDataCache();
			var cache = caches.get(uuid);
			boolean available = false;
			if (cache != null) synchronized (cache) {
				available = failure == null && caches.get(uuid) == cache && cache.hasPublishedStorageSnapshot()
						&& column.equals(getPointsPath()) && plugin.isEnabled()
						&& plugin.getPlaceholders() == placeholders;
			}
			placeholders.finishSharedPointDebit(uuid, known, available);
		};
		try {
			CompletionStage<Integer> completion = addPointsStorageAwareAsyncUnfenced(value, operationId);
			completion.whenComplete(finish);
			return completion;
		} catch (RuntimeException | Error failure) {
			finish.accept(null, failure);
			throw failure;
		}
	}

	private CompletionStage<Integer> addPointsStorageAwareAsyncUnfenced(int value, String operationId) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (!sharedPoints.applies() && operationId != null && !operationId.isEmpty()
				&& SharedMysqlPointMutator.canRecoverSharedMysqlPointJournals(plugin)) {
			return addPerServerPointsWithReplayClaim(sharedPoints, value, operationId);
		}
		if (!sharedPoints.usesMysqlPointMutations()) {
			PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value);
			Bukkit.getPluginManager().callEvent(event);
			if (event.isCancelled()) return CompletableFuture.completedFuture(getPoints());
			int newTotal = getPoints() + event.getPoints();
			setPoints(newTotal, false);
			return CompletableFuture.completedFuture(newTotal);
		}
		if (sharedPoints.applies() && operationId != null && !operationId.isEmpty()) {
			return addSharedPointsWithReplayLookup(sharedPoints, value, operationId);
		}

		PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value);
		Bukkit.getPluginManager().callEvent(event);
		if (event.isCancelled()) return CompletableFuture.completedFuture(getPoints());

		CompletableFuture<Integer> completion = new CompletableFuture<>();
		String pointsColumn = getPointsPath();
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedMysqlPointMutator.AddResult result = sharedPoints.addCommittedToColumn(this,
							event.getPoints(), operationId, pointsColumn);
					if (result.success()) completion.complete(result.total());
					else completion.completeExceptionally(
							result.outcome() == SharedMysqlPointMutator.MutationOutcome.REJECTED
							? new PointAdditionNotStartedException()
							: new IllegalStateException("Unable to persist shared MySQL points"));
				} catch (Throwable failure) {
					completion.completeExceptionally(failure);
				}
			});
		} catch (RuntimeException rejected) {
			plugin.debug(rejected);
			completion.completeExceptionally(rejected);
		}
		return completion;
	}

	/**
	 * Claims the shared reward-operation journal before invoking a PerServerPoints
	 * receive hook. The journal prevents another backend from running that hook
	 * and creating a second server-local credit for the same operation.
	 */
	private CompletionStage<Integer> addPerServerPointsWithReplayClaim(SharedMysqlPointMutator sharedPoints,
			int value, String operationId) {
		CompletableFuture<Integer> completion = new CompletableFuture<>();
		String uuid = getUUID();
		String journalPointsPath = "Points";
		ReplayPointKey replayKey = new ReplayPointKey(plugin, operationId, uuid, journalPointsPath, value);
		CompletableFuture<Integer> existing = IN_FLIGHT_POINT_REPLAYS.putIfAbsent(replayKey, completion);
		if (existing != null) return existing;
		completion.whenComplete((ignored, failure) -> IN_FLIGHT_POINT_REPLAYS.remove(replayKey, completion));
		Player player = getPlayer();
		String claimOwner = UUID.randomUUID().toString();
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedPointAdditionJournal.HookClaim claim = sharedPoints.claimPointAdditionHook(operationId, uuid,
							journalPointsPath, value, claimOwner);
					if (claim.completed()) {
						SharedMysqlCacheReconciler.invalidateAndRefreshOnWorker(plugin, getUUID(), getPointsPath());
						completion.complete(claim.total());
						return;
					}
					if (!claim.claimed()) {
						if (claim.requiresReconciliation()) {
							reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
									claimOwner, completion, null);
						} else {
							completion.completeExceptionally(new IllegalStateException(
										"Shared MySQL point addition is already being confirmed"));
						}
						return;
					}
					BukkitCompletionScheduler.run(plugin, player,
							() -> completePerServerPointAddition(sharedPoints, value, operationId, uuid, journalPointsPath,
									claimOwner, completion),
							() -> releaseUnstartedSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
									claimOwner, completion));
				} catch (Throwable failure) {
					completion.completeExceptionally(failure);
				}
			});
		} catch (RuntimeException rejected) {
			plugin.debug(rejected);
			completion.completeExceptionally(rejected);
		}
		return completion;
	}

	private void completePerServerPointAddition(SharedMysqlPointMutator sharedPoints, int value, String operationId,
			String uuid, String journalPointsPath, String claimOwner, CompletableFuture<Integer> completion) {
		boolean hookStarted = false;
		try {
			String localPointsPath;
			Integer adjusted;
			synchronized (this) {
				// A pre-hook mode flip proves no listener has run, so release the exact
				// claim rather than allowing a shared-points retry to see a live owner.
				if (sharedPoints.applies()) {
					releaseUnstartedSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
							claimOwner, completion);
					return;
				}
				PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value, false);
				hookStarted = true;
				Bukkit.getPluginManager().callEvent(event);
				// Capture the local key and listener-adjusted delta while still on the
				// entity lane. The persistence transaction reads and credits that key.
				localPointsPath = getPointsPath();
				adjusted = event.isCancelled() ? null : Integer.valueOf(event.getPoints());
			}
			String capturedLocalPointsPath = localPointsPath;
			Integer capturedAdjusted = adjusted;
			try {
				plugin.getTimer().execute(() -> {
					try {
						// The receive hook already ran. Do not write to a potentially shared
						// column if a reload changed the mode or local key after that hook.
						if (sharedPoints.applies() || !capturedLocalPointsPath.equals(getPointsPath())) {
							reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath,
									value, claimOwner, completion, new IllegalStateException(
											"Point storage mode changed after the PerServerPoints receive hook"));
							return;
						}
						// This transaction credits the local column and completes the shared
						// journal together. It bypasses legacy UserData writes, which cannot
						// report a durable MySQL failure to this caller.
						SharedMysqlPointMutator.AddResult result = sharedPoints.settlePerServerClaimedPointAddition(
								this, operationId, uuid, journalPointsPath, capturedLocalPointsPath, value, claimOwner,
								capturedAdjusted);
						if (result.success()) completion.complete(result.total());
						else reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath,
										value, claimOwner, completion, new IllegalStateException(
												"Unable to persist PerServerPoints reward completion"));
					} catch (Throwable failure) {
						reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
								claimOwner, completion, failure);
					}
				});
			} catch (RuntimeException rejected) {
				reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
						claimOwner, completion, rejected);
			}
		} catch (Throwable failure) {
			if (hookStarted) {
				reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
						claimOwner, completion, failure);
			} else {
				releaseUnstartedSharedPointAddition(sharedPoints, operationId, uuid, journalPointsPath, value,
						claimOwner, completion);
			}
		}
	}

	/**
	 * Claims the durable reward-operation journal before returning to the Bukkit
	 * lane for the receive event. JDBC therefore never blocks that lane, and the
	 * claim prevents another shared-MySQL backend from invoking listeners again.
	 */
	private CompletionStage<Integer> addSharedPointsWithReplayLookup(SharedMysqlPointMutator sharedPoints, int value,
			String operationId) {
		CompletableFuture<Integer> completion = new CompletableFuture<>();
		String uuid = getUUID();
		String pointsPath = getPointsPath();
		ReplayPointKey replayKey = new ReplayPointKey(plugin, operationId, uuid, pointsPath, value);
		CompletableFuture<Integer> existing = IN_FLIGHT_POINT_REPLAYS.putIfAbsent(replayKey, completion);
		if (existing != null) return existing;
		completion.whenComplete((ignored, failure) -> IN_FLIGHT_POINT_REPLAYS.remove(replayKey, completion));
		// Entity lookup is Bukkit-owned, so retain the player before persistence
		// submission just as callback-based point mutations do.
		Player player = getPlayer();
		String claimOwner = java.util.UUID.randomUUID().toString();
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedPointAdditionJournal.HookClaim claim = sharedPoints.claimPointAdditionHook(operationId, uuid,
							pointsPath, value, claimOwner);
					if (claim.completed()) {
						SharedMysqlCacheReconciler.invalidateAndRefreshOnWorker(plugin, getUUID(), getPointsPath());
						completion.complete(claim.total());
						return;
					}
					if (!claim.claimed()) {
						if (claim.requiresReconciliation()) {
							reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value,
									claimOwner, completion, null);
						} else {
							completion.completeExceptionally(new IllegalStateException(
										"Shared MySQL point addition is already being confirmed"));
						}
						return;
					}
					BukkitCompletionScheduler.run(plugin, player,
							() -> {
								try {
									submitSharedPointAdditionAfterReplayLookup(sharedPoints, value, operationId, uuid,
											pointsPath, claimOwner, completion);
								} catch (Throwable failure) {
									reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value,
											claimOwner, completion, failure);
								}
					}, () -> releaseUnstartedSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value,
							claimOwner, completion));
				} catch (Throwable failure) {
					completion.completeExceptionally(failure);
				}
			});
		} catch (RuntimeException rejected) {
			plugin.debug(rejected);
			completion.completeExceptionally(rejected);
		}
		return completion;
	}

	/**
	 * A receive hook can have arbitrary effects outside the points table. Once it
	 * was claimed, a scheduler or lifecycle failure must therefore remain a
	 * durable reconciliation task instead of being retried on another backend.
	 * This method never performs JDBC on the Bukkit/entity lane.
	 */
	private void reportIndeterminateSharedPointAddition(SharedMysqlPointMutator sharedPoints, String operationId,
			String uuid, String pointsPath, int requestedAmount, String claimOwner, CompletableFuture<Integer> completion,
			Throwable cause) {
		String message = "Shared MySQL point addition " + operationId
				+ " requires manual reconciliation; its receive hook will not be replayed";
		plugin.getLogger().severe(message);
		if (cause != null) plugin.debug(cause);
		completion.completeExceptionally(new IllegalStateException(message, cause));
		Runnable persist = () -> {
			try {
				sharedPoints.markPointAdditionIndeterminate(operationId, uuid, pointsPath, requestedAmount, claimOwner);
			} catch (SQLException failure) {
				plugin.getLogger().severe("Unable to persist indeterminate shared MySQL point addition " + operationId
						+ "; the existing claim remains for manual reconciliation");
				plugin.debug(failure);
			}
		};
		try {
			plugin.getTimer().execute(persist);
		} catch (RuntimeException rejected) {
			plugin.debug(rejected);
			try {
				plugin.getBukkitScheduler().runTaskAsynchronously(plugin, persist);
			} catch (RuntimeException asyncRejected) {
				plugin.debug(asyncRejected);
				// HOOK_STARTED is itself recognized as reconciliation-required after a
				// restart, so rejected lifecycle executors cannot make a retry unsafe.
			}
		}
	}

	/**
	 * A rejected scheduler never invoked the receive hook. Queue release of that
	 * exact durable claim on a database-safe worker. Scheduler completions can run
	 * on a Folia entity lane, so this callback must never open a JDBC connection
	 * directly. If shutdown rejects every database-safe worker, HOOK_STARTED is
	 * deliberately retained for reconciliation instead of making a retry unsafe.
	 * Started hooks still use the indeterminate path above.
	 */
	private static final class PointAdditionNotStartedException extends IllegalStateException {
		private static final long serialVersionUID = 1L;
		PointAdditionNotStartedException() { super("Shared MySQL point addition was not started; retry is safe"); }
	}

	private void releaseUnstartedSharedPointAddition(SharedMysqlPointMutator sharedPoints, String operationId,
			String uuid, String pointsPath, int requestedAmount, String claimOwner, CompletableFuture<Integer> completion) {
		Runnable release = () -> {
			try {
				sharedPoints.releaseUnstartedPointAdditionHook(operationId, uuid, pointsPath, requestedAmount, claimOwner);
				completion.completeExceptionally(
						new PointAdditionNotStartedException());
			} catch (SQLException failure) {
				plugin.getLogger().severe("Unable to release unstarted shared MySQL point addition " + operationId
						+ "; retaining its claim for manual reconciliation");
				plugin.debug(failure);
				completion.completeExceptionally(
						new IllegalStateException("Unable to release unstarted shared MySQL point addition", failure));
			}
		};
		try {
			plugin.getTimer().execute(release);
		} catch (RuntimeException persistenceRejected) {
			plugin.debug(persistenceRejected);
			try {
				plugin.getBukkitScheduler().runTaskAsynchronously(plugin, release);
			} catch (RuntimeException asyncRejected) {
				plugin.debug(asyncRejected);
				plugin.getLogger().severe("Unable to schedule release of unstarted shared MySQL point addition "
						+ operationId + "; retaining its claim for manual reconciliation");
				completion.completeExceptionally(new IllegalStateException(
							"Unable to schedule release of unstarted shared MySQL point addition; retry requires reconciliation",
							asyncRejected));
			}
		}
	}

	private record ReplayPointKey(VotingPluginMain plugin, String operationId, String uuid, String pointsPath,
			int requestedAmount) { }

	private void submitSharedPointAdditionAfterReplayLookup(SharedMysqlPointMutator sharedPoints, int value,
			String operationId, String uuid, String pointsPath, String claimOwner, CompletableFuture<Integer> completion) {
		PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value, false);
		Bukkit.getPluginManager().callEvent(event);
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedMysqlPointMutator.AddResult result = sharedPoints.settleClaimedPointAddition(this, operationId,
							uuid, pointsPath, value, claimOwner,
							event.isCancelled() ? null : Integer.valueOf(event.getPoints()));
					if (result.success()) completion.complete(result.total());
					else reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value,
							claimOwner, completion, new IllegalStateException("Unable to persist shared MySQL points"));
				} catch (Throwable failure) {
					reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value,
							claimOwner, completion, failure);
				}
			});
		} catch (RuntimeException rejected) {
			reportIndeterminateSharedPointAddition(sharedPoints, operationId, uuid, pointsPath, value, claimOwner,
					completion, rejected);
		}
	}

	/** Retires an idempotent point-addition record after its replay checkpoint is durable. */
	public CompletionStage<Void> acknowledgeStorageAwarePointOperation(String operationId) {
		return new SharedMysqlPointMutator(plugin).acknowledgePointAddition(operationId);
	}

	/**
	 * Adds points and reports the committed total after shared-MySQL persistence
	 * completes. The callback runs on the user's Bukkit/entity lane.
	 */
	public void addPointsStorageAware(int value, Consumer<Integer> completion) {
		addPointsStorageAware(value, (success, total) -> completion.accept(total));
	}

	/**
	 * Applies one shared-MySQL add operation for a collection of users on a
	 * single persistence task. This keeps administrative bulk commands from
	 * flooding the bounded persistence executor with one task per user.
	 *
	 * @param plugin plugin owning the persistence executor
	 * @param users users to update
	 * @param value points delta
	 * @param completion callback invoked on the Bukkit lane for every user
	 */
	public static void addPointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users, int value,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		addPointsStorageAware(plugin, users, value, "admin-bulk-points/" + UUID.randomUUID(), completion);
	}

	public static void addPointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users, int value,
			String batchOperationId, BiConsumer<VotingPluginUser, Boolean> completion) {
		addPointsStorageAware(plugin, users, capturePlayersIfNeeded(plugin, users), value, batchOperationId, completion);
	}

	public static void addPointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users,
			java.util.Map<VotingPluginUser, Player> players, int value, String batchOperationId,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (!sharedPoints.usesMysqlPointMutations()) {
			for (VotingPluginUser user : users) {
				user.userDataFetechMode(UserDataFetchMode.NO_CACHE);
				user.addPointsStorageAware(value, (success, ignored) -> completion.accept(user, success));
			}
			return;
		}
		java.util.IdentityHashMap<VotingPluginUser, Integer> eventAmounts = new java.util.IdentityHashMap<>();
		java.util.IdentityHashMap<VotingPluginUser, String> pointColumns = new java.util.IdentityHashMap<>();
		for (VotingPluginUser user : users) {
			PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(user, value);
			Bukkit.getPluginManager().callEvent(event);
			if (!event.isCancelled()) {
				eventAmounts.put(user, event.getPoints());
				pointColumns.put(user, user.getPointsPath());
			}
		}
		bulkSharedMysqlMutation(plugin, users, players, completion,
				(mutator, user) -> {
					Integer amount = eventAmounts.get(user);
					if (amount == null) return false;
					// Every member of a bulk operation gets its own durable id. A
					// connection loss after commit must be confirmable per player;
					// sharing one id would make a retry unable to distinguish which
					// rows were already credited.
					String operationId = bulkPointOperationId("admin-bulk-points/", batchOperationId, user.getUUID());
					boolean success = mutator.addCommittedToColumn(user, amount, operationId,
							pointColumns.get(user)).success();
					if (success) mutator.acknowledgePointAdditionNow(operationId);
					return success;
				},
				(user, done) -> done.accept(false), false);
	}

	/**
	 * Applies one shared-MySQL absolute point update for a collection of users
	 * on a single persistence task.
	 *
	 * @param plugin plugin owning the persistence executor
	 * @param users users to update
	 * @param value new point total
	 * @param completion callback invoked on the Bukkit lane for every user
	 */
	public static void setPointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users, int value,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		setPointsStorageAware(plugin, users, capturePlayersIfNeeded(plugin, users), value, completion);
	}

	public static void setPointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users,
			java.util.Map<VotingPluginUser, Player> players, int value,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		java.util.IdentityHashMap<VotingPluginUser, String> pointColumns = capturePointColumns(users);
		bulkSharedMysqlMutation(plugin, users, players, completion,
				(mutator, user) -> mutator.setCommittedInColumn(user, value, pointColumns.get(user)),
				(user, done) -> {
					user.setPoints(value);
					done.accept(true);
				}, false);
	}

	/**
	 * Sets points without performing shared-MySQL I/O on the caller thread and
	 * reports whether the durable update affected the user row.
	 *
	 * @param value new point total
	 * @param completion completion callback on the user's Bukkit/entity lane
	 */
	public void setPointsStorageAware(int value, Consumer<Boolean> completion) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (!sharedPoints.usesMysqlPointMutations()) {
			setPoints(value);
			completion.accept(true);
			return;
		}
		Player player = getPlayer();
		String pointsColumn = getPointsPath();
		var placeholders = plugin.getPlaceholders();
		Consumer<Boolean> admission = placeholders == null ? null
				: placeholders.sharedPointAdmissionCompletion(UUID.fromString(getUUID()));
		try {
			plugin.getTimer().execute(() -> {
				boolean updated;
				boolean settled = false;
				try {
					updated = sharedPoints.setCommittedInColumn(this, value, pointsColumn);
					settled = true;
				} finally {
					if (admission != null) admission.accept(settled);
				}
				BukkitCompletionScheduler.run(plugin, player, () -> completion.accept(updated));
			});
		} catch (RuntimeException rejected) {
			if (admission != null) admission.accept(false);
			plugin.debug(rejected);
			BukkitCompletionScheduler.run(plugin, player, () -> completion.accept(false));
		}
	}

	/**
	 * Applies one shared-MySQL conditional removal for a collection of users on
	 * a single persistence task.
	 *
	 * @param plugin plugin owning the persistence executor
	 * @param users users to update
	 * @param value points to remove
	 * @param completion callback invoked on the Bukkit lane for every user
	 */
	public static void removePointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users, int value,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		removePointsStorageAware(plugin, users, value, "admin-bulk-remove/" + UUID.randomUUID(), completion);
	}

	public static void removePointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users, int value,
			String batchOperationId, BiConsumer<VotingPluginUser, Boolean> completion) {
		removePointsStorageAware(plugin, users, capturePlayersIfNeeded(plugin, users), value, batchOperationId, completion);
	}

	public static void removePointsStorageAware(VotingPluginMain plugin, List<VotingPluginUser> users,
			java.util.Map<VotingPluginUser, Player> players, int value, String batchOperationId,
			BiConsumer<VotingPluginUser, Boolean> completion) {
		java.util.IdentityHashMap<VotingPluginUser, String> pointColumns = capturePointColumns(users);
		bulkSharedMysqlMutation(plugin, users, players, completion,
				(mutator, user) -> {
					String operationId = bulkPointOperationId("admin-bulk-remove/", batchOperationId, user.getUUID());
					boolean success = mutator.removeCommittedFromColumn(user, value, operationId,
							pointColumns.get(user)).success();
					if (success) mutator.acknowledgePointAdditionNow(operationId);
					return success;
				},
				(user, done) -> user.removePoints(value, done), true);
	}

	private static java.util.IdentityHashMap<VotingPluginUser, String> capturePointColumns(
			List<VotingPluginUser> users) {
		java.util.IdentityHashMap<VotingPluginUser, String> pointColumns = new java.util.IdentityHashMap<>();
		for (VotingPluginUser user : users) pointColumns.put(user, user.getPointsPath());
		return pointColumns;
	}

	private static java.util.IdentityHashMap<VotingPluginUser, Player> capturePlayers(List<VotingPluginUser> users) {
		java.util.IdentityHashMap<VotingPluginUser, Player> players = new java.util.IdentityHashMap<>();
		for (VotingPluginUser user : users) players.put(user, user.getPlayer());
		return players;
	}

	private static java.util.IdentityHashMap<VotingPluginUser, Player> capturePlayersIfNeeded(
			VotingPluginMain plugin, List<VotingPluginUser> users) {
		if (!new SharedMysqlPointMutator(plugin).usesMysqlPointMutations()) {
			return new java.util.IdentityHashMap<>();
		}
		return capturePlayers(users);
	}

	static String bulkPointOperationId(String prefix, String batchOperationId, String userId) {
		UUID digest = UUID.nameUUIDFromBytes((batchOperationId + "/" + userId)
				.getBytes(java.nio.charset.StandardCharsets.UTF_8));
		return prefix + digest;
	}

	@FunctionalInterface
	private interface SharedPointMutation {
		boolean apply(SharedMysqlPointMutator mutator, VotingPluginUser user);
	}

	@FunctionalInterface
	private interface OrdinaryPointMutation {
		void apply(VotingPluginUser user, Consumer<Boolean> completion);
	}

	private static void bulkSharedMysqlMutation(VotingPluginMain plugin, List<VotingPluginUser> users,
			java.util.Map<VotingPluginUser, Player> capturedPlayers,
			BiConsumer<VotingPluginUser, Boolean> completion, SharedPointMutation sharedMutation,
			OrdinaryPointMutation ordinaryMutation, boolean authoritativeReadRequired) {
		if (users.isEmpty()) return;
		if (!new SharedMysqlPointMutator(plugin).usesMysqlPointMutations()) {
			for (VotingPluginUser user : users) {
				if (authoritativeReadRequired) user.userDataFetechMode(UserDataFetchMode.NO_CACHE);
				ordinaryMutation.apply(user, success -> completion.accept(user, success));
			}
			return;
		}
		List<Player> players = new ArrayList<>(users.size());
		for (VotingPluginUser user : users) players.add(capturedPlayers.get(user));
		java.util.IdentityHashMap<VotingPluginUser, java.util.ArrayDeque<Consumer<Boolean>>> admissions = new java.util.IdentityHashMap<>();
		for (VotingPluginUser user : users) {
			var placeholders = plugin.getPlaceholders();
			if (placeholders != null) {
				Consumer<Boolean> admission = placeholders.sharedPointAdmissionCompletion(UUID.fromString(user.getUUID()));
				if (admission != null) admissions.computeIfAbsent(user, ignored -> new java.util.ArrayDeque<>()).addLast(admission);
			}
		}
		Consumer<VotingPluginUser> abandon = user -> {
			var queue = admissions.get(user);
			Consumer<Boolean> admission = null;
			if (queue != null) synchronized (queue) { admission = queue.pollFirst(); }
			if (admission != null) admission.accept(false);
		};
		SharedPointMutation guarded = (mutator, user) -> {
			var queue = admissions.get(user);
			Consumer<Boolean> admission = null;
			if (queue != null) synchronized (queue) { admission = queue.pollFirst(); }
			boolean settled = false;
			try {
				boolean result = sharedMutation.apply(mutator, user);
				settled = true;
				return result;
			} finally {
				if (admission != null) admission.accept(settled);
			}
		};
		submitSharedMysqlChunk(plugin, users, players, 0, completion, guarded, abandon);
	}

	private static void submitSharedMysqlChunk(VotingPluginMain plugin, List<VotingPluginUser> users, List<Player> players,
			int start,
			BiConsumer<VotingPluginUser, Boolean> completion, SharedPointMutation sharedMutation, Consumer<VotingPluginUser> abandon) {
		int end = Math.min(start + BULK_POINT_BATCH_SIZE, users.size());
		Runnable persistenceWork = () -> {
			boolean[] results = new boolean[end - start];
			SharedMysqlPointMutator mutator = new SharedMysqlPointMutator(plugin);
			for (int index = start; index < end; index++) {
				try {
					results[index - start] = sharedMutation.apply(mutator, users.get(index));
				} catch (RuntimeException failure) {
					plugin.debug(failure);
				}
			}
			scheduleBulkCompletions(plugin, users, players, start, end, results, completion);
			if (end < users.size()) {
				submitSharedMysqlChunk(plugin, users, players, end, completion, sharedMutation, abandon);
			}
		};
		try {
			plugin.getTimer().execute(persistenceWork);
		} catch (RuntimeException rejected) {
			plugin.debug(rejected);
			for (int index = start; index < users.size(); index++) abandon.accept(users.get(index));
			scheduleBulkCompletions(plugin, users, players, start, users.size(), null, completion);
		}
	}

	private static void scheduleBulkCompletions(VotingPluginMain plugin, List<VotingPluginUser> users, List<Player> players,
			int start,
			int end, boolean[] results, BiConsumer<VotingPluginUser, Boolean> completion) {
		for (int index = start; index < end; index++) {
			VotingPluginUser user = users.get(index);
			Player player = players.get(index);
			boolean success = results != null && results[index - start];
			try {
				BukkitCompletionScheduler.run(plugin, player, () -> {
					try {
						completion.accept(user, success);
					} catch (RuntimeException failure) {
						plugin.debug(failure);
					}
				});
			} catch (RuntimeException schedulingFailure) {
				plugin.debug(schedulingFailure);
			}
		}
	}

	/** Adds points and reports both persistence success and the committed total. */
	public synchronized void addPointsStorageAware(int value, BiConsumer<Boolean, Integer> completion) {
		PlayerReceivePointsEvent event = new PlayerReceivePointsEvent(this, value);
		Bukkit.getPluginManager().callEvent(event);
		if (event.isCancelled()) {
			completion.accept(false, getPoints());
			return;
		}
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (!sharedPoints.usesMysqlPointMutations()) {
			int newTotal = getPoints() + event.getPoints();
			setPoints(newTotal, false);
			completion.accept(true, newTotal);
			return;
		}
		Player player = getPlayer();
		String pointsColumn = getPointsPath();
		PlaceHolders placeholders = plugin.getPlaceholders();
		Consumer<Boolean> admission = placeholders == null ? null
				: placeholders.sharedPointAdmissionCompletion(UUID.fromString(getUUID()));
		AtomicBoolean completed = new AtomicBoolean();
		BiConsumer<Boolean, Integer> completeOnce = (success, total) -> {
			if (completed.compareAndSet(false, true)) completion.accept(success, total);
		};
		try {
			plugin.getTimer().execute(() -> {
				SharedMysqlPointMutator.AddResult result;
				boolean settled = false;
				try {
					result = sharedPoints.addCommittedToColumn(this, event.getPoints(), pointsColumn);
					settled = true;
				} catch (RuntimeException failure) {
					plugin.debug(failure);
					result = new SharedMysqlPointMutator.AddResult(false, 0);
				} finally {
					if (admission != null) admission.accept(settled);
				}
				SharedMysqlPointMutator.AddResult outcome = result;
				BukkitCompletionScheduler.run(plugin, player,
						() -> completeOnce.accept(outcome.success(), outcome.total()));
			});
		} catch (RuntimeException rejected) {
			if (admission != null) admission.accept(false);
			plugin.debug(rejected);
			BukkitCompletionScheduler.run(plugin, player, () -> completeOnce.accept(false, 0));
		}
	}

	/**
	 * Adds one to the total votes.
	 */
	public void addTotal() {
		addMonthTotal();
		addAllTimeTotal();
	}

	/**
	 * Adds one to the daily total votes.
	 */
	public void addTotalDaily() {
		setDailyTotal(getDailyTotal() + 1);
	}

	/**
	 * Adds one to the weekly total votes.
	 */
	public void addTotalWeekly() {
		setWeeklyTotal(getWeeklyTotal() + 1);
	}

	/**
	 * Adds one to the weekly vote streak.
	 */
	@Deprecated
	public void addWeekVoteStreak() {
		setWeekVoteStreak(getWeekVoteStreak() + 1);
	}

	/**
	 * Handles a plugin messaging bungee vote.
	 *
	 * @param service   the service name
	 * @param time      the vote time
	 * @param text      the bungee message data
	 * @param setTotals whether to set the totals
	 * @param wasOnline whether the player was online
	 * @param broadcast whether to broadcast the vote
	 * @param num       the vote number
	 */
	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, false, false, null);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote, true, null);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote, UUID proxyVoteId) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote, true,
				proxyVoteId);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, UUID proxyVoteId) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyVoteId, false);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, UUID proxyVoteId, boolean targetedProxyVote) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyDelayValidationKnown, proxyVoteId, targetedProxyVote);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, boolean proxyQueueClassificationKnown, UUID proxyVoteId,
			boolean targetedProxyVote) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyQueueClassificationKnown, proxyVoteId, targetedProxyVote, true);
	}

	/**
	 * Normal event processing finished, but date accounting was not confirmed.
	 * A router must finish its remaining normal effects before quarantining the envelope.
	 */
	public static final class DateMilestoneAccountingException extends IllegalStateException {
		private static final long serialVersionUID = 1L;

		private DateMilestoneAccountingException() {
			super("Date milestone accounting is incomplete; retain the durable proxy envelope for reconciliation");
		}
	}

	/** Preserve the canonical wire real/test flag; existing callers retain their historical real-vote default. */
	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, boolean proxyQueueClassificationKnown, UUID proxyVoteId,
			boolean targetedProxyVote, boolean realVote) {
		bungeeVotePluginMessaging(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyQueueClassificationKnown, proxyVoteId, targetedProxyVote, realVote, time);
	}

	public void bungeeVotePluginMessaging(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, boolean proxyQueueClassificationKnown, UUID proxyVoteId,
			boolean targetedProxyVote, boolean realVote, long canonicalOccurrenceTime) {
		bungeeVotePluginMessagingEvent(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyQueueClassificationKnown, proxyVoteId, targetedProxyVote,
				realVote, canonicalOccurrenceTime);
	}

	/** Dispatches a legacy proxy vote and returns its final cancellation state. */
	public PlayerVoteEvent bungeeVotePluginMessagingEvent(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, boolean proxyQueueClassificationKnown, UUID proxyVoteId,
			boolean targetedProxyVote) {
		return bungeeVotePluginMessagingEvent(service, time, text, setTotals, wasOnline, broadcast, num, queuedProxyVote,
				proxyDelayValidationKnown, proxyQueueClassificationKnown, proxyVoteId, targetedProxyVote, true, time);
	}

	/** Preserves occurrence provenance and returns final cancellation; null when proxy mode is disabled. */
	public PlayerVoteEvent bungeeVotePluginMessagingEvent(String service, long time, VoteTotalsSnapshot text, boolean setTotals,
			boolean wasOnline, boolean broadcast, int num, boolean queuedProxyVote,
			boolean proxyDelayValidationKnown, boolean proxyQueueClassificationKnown, UUID proxyVoteId,
			boolean targetedProxyVote, boolean realVote, long canonicalOccurrenceTime) {
			if (plugin.getBungeeSettings().isUseBungeecoord()) {
			plugin.debug("Pluginmessaging vote for " + getPlayerName() + " on " + service);

			PlayerVoteEvent voteEvent = new PlayerVoteEvent(plugin.getVoteSiteManager().getVoteSite(service, true),
					getPlayerName(), service, realVote);
			voteEvent.setBungee(true);
			voteEvent.setVotingPluginUser(this);
			voteEvent.setForceBungee(true);
			voteEvent.setTime(time);
			voteEvent.setCanonicalOccurrenceTime(canonicalOccurrenceTime);
			voteEvent.setAddTotals(setTotals);
			voteEvent.setBungeeTextTotals(text);
			voteEvent.setProxyVoteId(proxyVoteId);
			voteEvent.setWasOnline(wasOnline);
			voteEvent.setBroadcast(broadcast);
			voteEvent.setVoteNumber(num);
			voteEvent.setQueuedProxyVote(queuedProxyVote);
				voteEvent.setProxyQueueClassificationKnown(proxyQueueClassificationKnown);
				voteEvent.setProxyDelayValidationKnown(proxyDelayValidationKnown);
				voteEvent.setTargetedProxyVote(targetedProxyVote);
				plugin.getServer().getPluginManager().callEvent(voteEvent);
				if (voteEvent.isDateMilestoneAccountingFailed()) throw new DateMilestoneAccountingException();
			return voteEvent;
		}
		return null;
	}

	/**
	 * Checks if the user can vote on all sites.
	 *
	 * @return true, if the user can vote on all sites
	 */
	public boolean canVoteAll() {
		for (VoteSite voteSite : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!voteSite.isHidden()) {
				boolean canVote = canVoteSite(voteSite);
				if (!canVote) {
					return false;
				}
			}
		}
		return true;
	}

	/**
	 * Checks if the user can vote on any site.
	 *
	 * @return true, if the user can vote on any site
	 */
	public boolean canVoteAny() {
		for (VoteSite voteSite : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!voteSite.isIgnoreCanVote() && !voteSite.isHidden()) {
				boolean canVote = canVoteSite(voteSite);
				if (canVote) {
					return true;
				}
			}
		}
		return false;
	}

	/**
	 * Checks if the user can vote on the specified site.
	 *
	 * @param voteSite the vote site
	 * @return true, if the user can vote on the site
	 */
	public boolean canVoteSite(VoteSite voteSite) {
		long time = getTime(voteSite);
		if (time == 0) {
			return true;
		}
		try {
			LocalDateTime now = plugin.getTimeChecker().getTime();
			LocalDateTime lastVote = LocalDateTime.ofInstant(Instant.ofEpochMilli(time), ZoneId.systemDefault())
					.plusHours(plugin.getOptions().getTimeHourOffSet());

			if (!voteSite.isVoteDelayDaily()) {
				ParsedDuration voteDelay = voteSite.getVoteDelay();

				// Preserve old behavior: if delay is 0, you can never vote again (unless daily
				// reset mode)
				if (voteDelay == null || voteDelay.isEmpty() || voteDelay.getMillis() == 0L) {
					return false;
				}

				LocalDateTime nextVote = lastVote.plus(Duration.ofMillis(voteDelay.getMillis()));
				return now.isAfter(nextVote);
			}

			// Daily reset logic unchanged
			LocalDateTime resetTime = lastVote.withHour(voteSite.getVoteDelayDailyHour()).withMinute(0).withSecond(0);
			LocalDateTime resetTimeTomorrow = resetTime.plusHours(24);

			if (lastVote.isBefore(resetTime)) {
				return now.isAfter(resetTime);
			} else {
				return now.isAfter(resetTimeTomorrow);
			}
		} catch (Exception e) {
			e.printStackTrace();
		}
		return false;
	}

	/**
	 * Checks if the user has voted on all sites.
	 *
	 * @return true, if the user has voted on all sites
	 */
	public boolean checkAllVotes() {
		VotingPluginUser user = this;

		ArrayList<Integer> months = new ArrayList<>();
		ArrayList<Integer> days = new ArrayList<>();

		for (VoteSite voteSite : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (voteSite.isEnabled() && !voteSite.isHidden()) {
				long time = user.getTime(voteSite);
				if (time == 0) {
					return false;
				}
				months.add(MiscUtils.getInstance().getMonthFromMili(time));
				days.add(MiscUtils.getInstance().getDayFromMili(time));
			}
		}

		// check months
		for (Integer month : months) {
			if (!months.get(0).equals(month)) {
				return false;
			}
		}

		// check days
		for (Integer day : days) {
			if (!days.get(0).equals(day)) {
				return false;
			}
		}

		return true;
	}

	/**
	 * Checks if the user has voted on almost all sites.
	 *
	 * @return true, if the user has voted on almost all sites
	 */
	public boolean checkAlmostAllVotes() {
		if (getSitesNotVotedOn() <= 1) {
			return true;
		}
		return false;
	}

	/**
	 * Checks the day vote streak and updates it if necessary.
	 *
	 * @param forceBungee whether to force bungee
	 */
	@Deprecated
	public void checkDayVoteStreak(boolean forceBungee) {
		if (!voteStreakUpdatedToday(LocalDateTime.now())) {
			if (!plugin.getSpecialRewardsConfig().isVoteStreakRequirementUsePercentage() || hasPercentageTotal(
					TopVoter.Daily, plugin.getSpecialRewardsConfig().getVoteStreakRequirementDay(), null)) {
				plugin.extraDebug("Adding day vote streak to " + getUUID() + " "
						+ plugin.getSpecialRewardsConfig().isVoteStreakRequirementUsePercentage() + " "
						+ hasPercentageTotal(TopVoter.Daily,
								plugin.getSpecialRewardsConfig().getVoteStreakRequirementDay(), null));
				addDayVoteStreak();
				plugin.getSpecialRewards().checkVoteStreak(null, this, "Day", forceBungee);
				setDayVoteStreakLastUpdate(System.currentTimeMillis());
			}
		}
	}

	/**
	 * Clears the offline votes.
	 */
	public void clearOfflineVotes() {
		setOfflineVotes(new ArrayList<>());
		setOfflineRewards(new ArrayList<>());
	}

	/**
	 * Clears the total votes for all top voter categories.
	 */
	public void clearTotals() {
		for (TopVoter top : TopVoter.values()) {
			resetTotals(top);
		}
	}

	/**
	 * Gets the all-time total votes.
	 *
	 * @return the all-time total votes
	 * @deprecated Use getTotal(TopVoter.AllTime) when able instead
	 */
	@Deprecated
	public int getAllTimeTotal() {
		return getTotal(TopVoter.AllTime);
	}

	/**
	 * Gets the best day vote streak.
	 *
	 * @return the best day vote streak
	 */
	@Deprecated
	public int getBestDayVoteStreak() {
		return getData().getInt("BestDayVoteStreak");
	}

	/**
	 * Gets the best month vote streak.
	 *
	 * @return the best month vote streak
	 */
	@Deprecated
	public int getBestMonthVoteStreak() {
		return getData().getInt("BestMonthVoteStreak");
	}

	/**
	 * Gets the best week vote streak.
	 *
	 * @return the best week vote streak
	 */
	@Deprecated
	public int getBestWeekVoteStreak() {
		return getData().getInt("BestWeekVoteStreak");
	}

	/**
	 * Checks if the cooldown check is enabled.
	 *
	 * @return true, if the cooldown check is enabled
	 */
	public boolean getCoolDownCheck() {
		return getData().getBoolean(getCoolDownCheckPath());
	}

	/**
	 * Gets the path for the cooldown check.
	 *
	 * @return the cooldown check path
	 */
	public String getCoolDownCheckPath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "CoolDownCheck_" + plugin.getBungeeSettings().getServerNameStorage();
		}
		return "CoolDownCheck";
	}

	/**
	 * Checks if the cooldown check is enabled for a specific vote site.
	 *
	 * @param site the vote site
	 * @return true, if the cooldown check is enabled for the site
	 */
	public boolean getCoolDownCheckSite(VoteSite site) {
		HashMap<String, Boolean> coolDownChecks = getCoolDownCheckSiteList();
		if (coolDownChecks.containsKey(site.getKey())) {
			return coolDownChecks.get(site.getKey()).booleanValue();
		}
		return false;
	}

	/**
	 * Gets the list of cooldown checks for all vote sites.
	 *
	 * @return the list of cooldown checks for all vote sites
	 */
	public HashMap<String, Boolean> getCoolDownCheckSiteList() {
		HashMap<String, Boolean> coolDownChecks = new HashMap<>();
		ArrayList<String> coolDownCheck = getData().getStringList(getCoolDownCheckSitePath());
		for (String str : coolDownCheck) {
			String[] data = str.split("//");
			if (data.length > 1 && plugin.getVoteSiteManager().hasVoteSite(data[0])) {
				VoteSite site = plugin.getVoteSiteManager().getVoteSite(data[0], true);
				if (site != null) {
					Boolean b = Boolean.valueOf(data[1]);
					coolDownChecks.put(site.getKey(), b);
				}
			}
		}
		return coolDownChecks;
	}

	/**
	 * Gets the path for the cooldown check site list.
	 *
	 * @return the cooldown check site list path
	 */
	public String getCoolDownCheckSitePath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "CoolDownCheck_" + plugin.getBungeeSettings().getServerNameStorage() + "_Sites";
		}
		return "CoolDownCheck" + "_Sites";
	}

	/**
	 * Gets the daily total votes.
	 *
	 * @return the daily total votes
	 * @deprecated Use getTotal(TopVoter.Daily) instead
	 */
	@Deprecated
	public int getDailyTotal() {
		return getTotal(TopVoter.Daily);
	}

	/**
	 * Gets the day vote streak.
	 *
	 * @return the day vote streak
	 */
	@Deprecated
	public int getDayVoteStreak() {
		return getData().getInt("DayVoteStreak");
	}

	/**
	 * Gets the last update time for the day vote streak.
	 *
	 * @return the last update time for the day vote streak
	 */
	@Deprecated
	public long getDayVoteStreakLastUpdate() {
		String str = getData().getString("DayVoteStreakLastUpdate");
		if (str == null || str.isEmpty() || str.equals("null")) {
			return 0;
		}
		try {
			return Long.parseLong(str);
		} catch (NumberFormatException e) {
			return 0;
		}
	}

	/**
	 * Checks if the broadcast is disabled.
	 *
	 * @return true if the broadcast is disabled, false otherwise
	 */
	public boolean getDisableBroadcast() {
		return getUserData().getBoolean("DisableBroadcast");
	}

	/**
	 * Gets the day when the user has gotten all sites.
	 *
	 * @return the day when the user has gotten all sites
	 */
	public int getGottenAllSitesDay() {
		return getData().getInt(plugin.getVotingPluginUserManager().getGottenAllSitesDayPath(), 0);
	}

	/**
	 * Gets the day when the user has gotten almost all sites.
	 *
	 * @return the day when the user has gotten almost all sites
	 */
	public int getGottenAlmostAllSitesDay() {
		return getData().getInt(plugin.getVotingPluginUserManager().getGottenAlmostAllSitesDayPath(), 0);
	}

	/**
	 * Gets the highest daily total votes.
	 *
	 * @return the highest daily total votes
	 */
	public int getHighestDailyTotal() {
		return getData().getInt("HighestDailyTotal");
	}

	/**
	 * Returns whether this user has already claimed the NameMC like reward.
	 *
	 * @return true if claimed
	 */
	public boolean hasClaimedNameMCLikeReward() {
		return getUserData().getBoolean("NameMCLikeRewardClaimed");
	}

	/**
	 * Sets whether this user has already claimed the NameMC like reward.
	 *
	 * @param claimed true if claimed
	 */
	public void setClaimedNameMCLikeReward(boolean claimed) {
		// A completed NameMC reward must be durably persisted before clearing
		// its recovery marker; never leave this as an ordinary queued write.
		getUserData().setBoolean("NameMCLikeRewardClaimed", claimed, false);
	}

	/** Whether the NameMC grant may have started but is not yet confirmed. */
	public boolean isNameMCLikeRewardPending() {
		return getUserData().getBoolean("NameMCLikeRewardPending");
	}

	/** Persist/clear the NameMC replay fence on the user-data worker. */
	public void setNameMCLikeRewardPending(boolean pending) {
		getUserData().setBoolean("NameMCLikeRewardPending", pending, false);
	}

	/**
	 * Gets the highest monthly total votes.
	 *
	 * @return the highest monthly total votes
	 */
	public int getHighestMonthlyTotal() {
		return getData().getInt("HighestMonthlyTotal");
	}

	/**
	 * Gets the highest weekly total votes.
	 *
	 * @return the highest weekly total votes
	 */
	public int getHighestWeeklyTotal() {
		return getData().getInt("HighestWeeklyTotal");
	}

	/**
	 * Gets the total votes for the last month.
	 *
	 * @return the total votes for the last month
	 */
	public int getLastMonthTotal() {
		return getData().getInt("LastMonthTotal");
	}

	/**
	 * Gets the last votes for each vote site.
	 *
	 * @return a map of vote sites and the last vote time
	 */
	public HashMap<VoteSite, Long> getLastVotes() {
		HashMap<VoteSite, Long> lastVotes = new HashMap<>();
		ArrayList<String> lastVotesList = getUserData().getStringList("LastVotes");

		for (String str : lastVotesList) {
			String[] data = str.split("//");
			if (data.length <= 1) {
				continue;
			}

			String rawSiteKey = data[0];
			String rawTime = data[1];

			if (!plugin.getVoteSiteManager().hasVoteSite(rawSiteKey)) {
				continue;
			}

			VoteSite site = plugin.getVoteSiteManager().getVoteSite(rawSiteKey, true);
			if (site == null) {
				continue;
			}

			long time = 0;
			try {
				time = Long.parseLong(rawTime);
			} catch (NumberFormatException ignored) {
				time = 0;
			}

			lastVotes.put(site, time);
		}

		return lastVotes;
	}

	/**
	 * Gets the time of the last vote.
	 *
	 * @return the time of the last vote
	 */
	public Long getLastVoteTime() {
		Long time = Long.valueOf(0);
		for (Long value : getLastVotes().values()) {
			if (value.longValue() > time) {
				time = value;
			}
		}
		return time;
	}

	/**
	 * Gets the last vote time for a specific vote site.
	 *
	 * @param voteSite the vote site
	 * @return the last vote time for the vote site
	 */
	public long getLastVoteTimer(VoteSite voteSite) {
		HashMap<VoteSite, Long> times = getLastVotes();
		if (times.containsKey(voteSite)) {
			return times.get(voteSite).longValue();
		}
		return 0;
	}

	/**
	 * Gets the last vote times sorted in descending order.
	 *
	 * @return a map of vote sites and the last vote times sorted in descending
	 *         order
	 */
	public HashMap<VoteSite, Long> getLastVoteTimesSorted() {
		LinkedHashMap<VoteSite, Long> times = new LinkedHashMap<>();

		for (VoteSite voteSite : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			times.put(voteSite, getTime(voteSite));
		}
		LinkedHashMap<VoteSite, Long> sorted = new LinkedHashMap<>(
				times.entrySet().stream().sorted(Collections.reverseOrder(Map.Entry.comparingByValue()))
						.collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue)));
		return sorted;
	}

	/**
	 * Gets the total votes for the month.
	 *
	 * @return the total votes for the month
	 * @deprecated Use getTotal(TopVoter.Monthly) instead
	 */
	@Deprecated
	public int getMonthTotal() {
		return getTotal(TopVoter.Monthly);
	}

	/**
	 * Gets the month vote streak.
	 *
	 * @return the month vote streak
	 */
	@Deprecated
	public int getMonthVoteStreak() {
		return getData().getInt("MonthVoteStreak");
	}

	/**
	 * Gets the next time all sites are available for voting.
	 *
	 * @return the next time all sites are available for voting
	 */
	public long getNextTimeAllSitesAvailable() {
		long longest = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			long seconds = voteNextDurationTime(site);
			if (seconds > longest) {
				longest = seconds;
			}
		}

		return longest;
	}

	/**
	 * Gets the next time the first site is available for voting.
	 *
	 * @return seconds until first site is available, or 0 if none
	 */
	public long getNextTimeFirstSiteAvailable() {
		NextSite next = getNextSiteAvailable();
		return next == null ? 0 : next.getSecondsUntilAvailable();
	}

	/**
	 * Returns the next VoteSite that will become available, and how many seconds
	 * until it is available.
	 *
	 * - Only considers enabled sites. - Skips hidden sites (matching
	 * canVoteAll/canVoteAny intent for player-facing voting). - Only considers
	 * sites the player CANNOT currently vote on (seconds > 0).
	 *
	 * @return NextSite or null if there is no upcoming site (i.e. can vote all, or
	 *         no delays)
	 */
	public NextSite getNextSiteAvailable() {
		List<VoteSite> sites = plugin.getVoteSiteManager().getVoteSitesEnabled();
		if (sites == null || sites.isEmpty()) {
			return null;
		}

		VoteSite bestSite = null;
		long bestSeconds = 0;

		for (int i = 0; i < sites.size(); i++) {
			VoteSite site = sites.get(i);
			if (site == null) {
				continue;
			}

			// Match the same "don't care" sites as your other checks generally do
			if (!site.isEnabled() || site.isHidden()) {
				continue;
			}

			// If you can already vote, it isn't "next"
			if (canVoteSite(site)) {
				continue;
			}

			long seconds = voteNextDurationTime(site); // uses getTime(site) internally
			if (seconds <= 0) {
				continue;
			}

			if (bestSite == null || seconds < bestSeconds) {
				bestSite = site;
				bestSeconds = seconds;
			}
		}

		return bestSite == null ? null : new NextSite(bestSite, bestSeconds);
	}

	/**
	 * Gets the number of offline votes for the specified vote site.
	 *
	 * @param site the vote site
	 * @return the number of offline votes for the specified vote site
	 */
	public int getNumberOfOfflineVotes(VoteSite site) {
		ArrayList<String> offlineVotes = getOfflineVotes();
		int num = 0;
		for (String str : offlineVotes) {
			if (str.equals(site.getKey())) {
				num++;
			}
		}
		return num;
	}

	/**
	 * Gets the list of offline votes.
	 *
	 * @return the list of offline votes
	 */
	public ArrayList<String> getOfflineVotes() {
		return getUserData().getStringList("OfflineVotes");
	}

	/**
	 * Gets the points of the user.
	 *
	 * <p>On a Bukkit/Folia-owned thread with MySQL storage, this never waits for
	 * a shared-storage read. An unpublished or invalidated balance is reported as
	 * zero to legacy callers instead of throwing while the snapshot loads.
	 * This is a fail-closed compatibility fallback, not an authoritative balance:
	 * consumers that need to distinguish loading from a real zero should use
	 * {@link #getPointsIfLoaded()} and authorize spending only after a confirmed
	 * point mutation.</p>
	 *
	 * @return the published points, or zero while shared MySQL data is unavailable
	 */
	public int getPoints() {
		if (UserStorage.MYSQL.equals(plugin.getStorageType())
				&& plugin.getUserManager().getDataManager().mustDeferSharedStorageAccess()) {
			return getPointsIfLoaded().orElse(0);
		}
		return getUserData().getInt(getPointsPath());
	}

	/**
	 * Reads a point balance without performing MySQL I/O while the shared
	 * snapshot is unavailable. Unlike {@link #getPoints()}, a missing result
	 * is distinguishable from a genuinely zero balance. In MySQL mode this
	 * method uses only a published snapshot and honors pending point-debit
	 * fences; ordinary storage modes retain their existing read behavior.
	 *
	 * @return the available point balance, or empty while shared MySQL points
	 *         are loading, invalidated, or awaiting a confirmed mutation outcome
	 */
	public OptionalInt getPointsIfLoaded() {
		if (!UserStorage.MYSQL.equals(plugin.getStorageType())) {
			return OptionalInt.of(getUserData().getInt(getPointsPath()));
		}
		var placeholders = plugin.getPlaceholders();
		return placeholders == null ? OptionalInt.empty() : placeholders.getPointBalanceIfReady(this);
	}

	/**
	 * Gets the path for the points.
	 *
	 * @return the points path
	 */
	public String getPointsPath() {
		if (plugin.getBungeeSettings().isPerServerPoints()) {
			return plugin.getBungeeSettings().getServerNameStorage() + "_Points";
		}
		return "Points";
	}

	/**
	 * Gets the number of sites not voted on.
	 *
	 * @return the number of sites not voted on
	 */
	public int getSitesNotVotedOn() {
		int amount = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!site.isHidden()) {
				if (site.getPermissionToView().isEmpty() || hasPermission(site.getPermissionToView(), false)) {
					if (canVoteSite(site)) {
						amount++;
					}
				}
			}
		}
		return amount;
	}

	/**
	 * Match the existing offline result without resolving a live Bukkit player.
	 * Permission-gated sites are excluded because the normal call uses
	 * {@code hasPermission(permission, false)}, which returns false offline.
	 */
	public int getSitesNotVotedOnWithoutOnlinePermissions() {
		int amount = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!site.isHidden() && site.getPermissionToView().isEmpty() && canVoteSite(site)) amount++;
		}
		return amount;
	}

	public int getTotalNumberOfSites() {
		int amount = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!site.isHidden()) {
				if (site.getPermissionToView().isEmpty() || hasPermission(site.getPermissionToView(), false)) {
					amount++;
				}
			}
		}
		return amount;
	}

	/**
	 * Match the existing offline total without resolving a live Bukkit player.
	 * Permission-gated sites are excluded because the normal call uses
	 * {@code hasPermission(permission, false)}, which returns false offline.
	 */
	public int getTotalNumberOfSitesWithoutOnlinePermissions() {
		int amount = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!site.isHidden() && site.getPermissionToView().isEmpty()) amount++;
		}
		return amount;
	}

	public int getSitesVotedOn() {
		int amount = 0;
		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (!canVoteSite(site)) {
				amount++;
			}
		}
		return amount;
	}

	/**
	 * Gets the time.
	 *
	 * @param voteSite the vote site
	 * @return the time
	 */
	public long getTime(VoteSite voteSite) {
		HashMap<VoteSite, Long> lastVotes = getLastVotes();
		if (lastVotes.containsKey(voteSite)) {
			return lastVotes.get(voteSite);
		}
		return 0;
	}

	/**
	 * Gets the top voter player.
	 *
	 * @return the top voter player
	 */
	public TopVoterPlayer getTopVoterPlayer() {
		return new TopVoterPlayer(UUID.fromString(getUUID()), getPlayerName(), getLastOnline());
	}

	/**
	 * Gets the total votes for the specified top voter category.
	 *
	 * @param top the top voter category
	 * @return the total votes for the specified top voter category
	 */
	public int getTotal(TopVoter top) {
		switch (top) {
		case AllTime:
			return getUserData().getInt("AllTimeTotal");
		case Daily:
			return getUserData().getInt("DailyTotal");
		case Monthly:
			if (plugin.getConfigFile().isUseMonthDateTotalsAsPrimaryTotal()) {
				return getData().getInt(plugin.getVotingPluginUserManager().getMonthTotalsWithDatePath());
			}
			return getData().getInt("MonthTotal");
		case Weekly:
			return getUserData().getInt("WeeklyTotal");
		default:
			break;
		}
		return 0;
	}

	/**
	 * Gets the total votes for the specified top voter category at a specific time.
	 *
	 * @param top    the top voter category
	 * @param atTime the specific time
	 * @return the total votes for the specified top voter category at the specific
	 *         time
	 */
	public int getTotal(TopVoter top, LocalDateTime atTime) {
		switch (top) {
		case AllTime:
			return getUserData().getInt("AllTimeTotal");
		case Daily:
			return getUserData().getInt("DailyTotal");
		case Monthly:
			if (plugin.getConfigFile().isUseMonthDateTotalsAsPrimaryTotal()) {
				return getData().getInt(plugin.getVotingPluginUserManager().getMonthTotalsWithDatePath(atTime));
			}
			return getData().getInt("MonthTotal");
		case Weekly:
			return getUserData().getInt("WeeklyTotal");
		default:
			break;
		}
		return 0;
	}

	/**
	 * Gets the number of votes for the vote party.
	 *
	 * @return the number of votes for the vote party
	 */
	public int getVotePartyVotes() {
		return getUserData().getInt("VotePartyVotes");
	}

	/**
	 * Gets the vote shop identifier limit.
	 *
	 * @param identifier the identifier for the vote shop
	 * @return the vote shop identifier limit
	 */
	public int getVoteShopIdentifierLimit(String identifier) {
		String path = "VoteShopLimit" + identifier;
		if (usesSharedMysqlPoints()) {
			// Placeholder and GUI rendering may run on the Bukkit main thread or a
			// Folia-owned tick thread. This accessor therefore never performs JDBC for
			// shared MySQL; purchases remain protected by their atomic reservation.
			return getData().getInt(path,
					isCached() ? UserDataFetchMode.CACHE_ONLY : UserDataFetchMode.TEMP_ONLY);
		}
		return getData().getInt(path);
	}

	/**
	 * Gets the weekly total votes.
	 *
	 * @return the weekly total votes
	 * @deprecated Use getTotal(TopVoter.Weekly) instead
	 */
	@Deprecated
	public int getWeeklyTotal() {
		return getTotal(TopVoter.Weekly);
	}

	/**
	 * Gets the week vote streak.
	 *
	 * @return the week vote streak
	 */
	@Deprecated
	public int getWeekVoteStreak() {
		return getData().getInt("WeekVoteStreak");
	}

	/**
	 * Gives the daily top voter award.
	 *
	 * @param place the place of the top voter
	 * @param path  the path to the reward configuration
	 */
	public void giveDailyTopVoterAward(int place, String path) {
		giveDailyTopVoterAward(place, path, null);
	}

	public void giveDailyTopVoterAward(int place, String path, Integer archivedVotes) {
		SpecialRewardType type = SpecialRewardType.TOPVOTER;
		type.setType("Daily");
		type.setAmount(1);
		PlayerSpecialRewardEvent event = new PlayerSpecialRewardEvent(this, type, null);
		Bukkit.getPluginManager().callEvent(event);

		if (event.isCancelled()) {
			return;
		}
		new RewardBuilder(plugin.getSpecialRewardsConfig().getData(),
				plugin.getSpecialRewardsConfig().getDailyAwardRewardsPath(path)).withPlaceHolder("place", "" + place)
				.withPlaceHolder("topvoter", "Daily").withPlaceHolder("votes", "" + (archivedVotes == null ? getTotal(TopVoter.Daily) : archivedVotes))
				.setOnline(isOnline()).send(this);
	}

	/**
	 * Gives the monthly top voter award.
	 *
	 * @param place the place of the top voter
	 * @param path  the path to the reward configuration
	 */
	public void giveMonthlyTopVoterAward(int place, String path) {
		giveMonthlyTopVoterAward(place, path, null);
	}

	public void giveMonthlyTopVoterAward(int place, String path, Integer archivedVotes) {
		SpecialRewardType type = SpecialRewardType.TOPVOTER;
		type.setType("Monthly");
		type.setAmount(1);
		PlayerSpecialRewardEvent event = new PlayerSpecialRewardEvent(this, type, null);
		Bukkit.getPluginManager().callEvent(event);

		if (event.isCancelled()) {
			return;
		}
		new RewardBuilder(plugin.getSpecialRewardsConfig().getData(),
				plugin.getSpecialRewardsConfig().getMonthlyAwardRewardsPath(path)).withPlaceHolder("place", "" + place)
				.withPlaceHolder("topvoter", "Monthly").withPlaceHolder("votes", "" + (archivedVotes == null ? getTotal(TopVoter.Monthly) : archivedVotes))
				.setOnline(isOnline()).send(this);
	}

	/**
	 * Gives the weekly top voter award.
	 *
	 * @param place the place of the top voter
	 * @param path  the path to the reward configuration
	 */
	public void giveWeeklyTopVoterAward(int place, String path) {
		giveWeeklyTopVoterAward(place, path, null);
	}

	public void giveWeeklyTopVoterAward(int place, String path, Integer archivedVotes) {
		SpecialRewardType type = SpecialRewardType.TOPVOTER;
		type.setType("Weekly");
		type.setAmount(1);
		PlayerSpecialRewardEvent event = new PlayerSpecialRewardEvent(this, type, null);
		Bukkit.getPluginManager().callEvent(event);

		if (event.isCancelled()) {
			return;
		}
		new RewardBuilder(plugin.getSpecialRewardsConfig().getData(),
				plugin.getSpecialRewardsConfig().getWeeklyAwardRewardsPath(path)).withPlaceHolder("place", "" + place)
				.withPlaceHolder("topvoter", "Weekly").withPlaceHolder("votes", "" + (archivedVotes == null ? getTotal(TopVoter.Weekly) : archivedVotes))
				.setOnline(isOnline()).send(this);
	}

	/**
	 * Gets how many unique vote sites this user has voted on today.
	 *
	 * Uses existing LastVotes data (no storage). A site counts if its last-vote
	 * timestamp falls on "today" using VotingPlugin's time offset.
	 *
	 * @return number of unique sites voted on today
	 */
	public long getUniqueVoteSitesToday() {
		LocalDateTime now = plugin.getTimeChecker().getTime();
		LocalDate today = now.toLocalDate();

		long count = 0;

		for (VoteSite site : plugin.getVoteSiteManager().getVoteSitesEnabled()) {
			if (site == null || !site.isEnabled() || site.isHidden()) {
				continue;
			}

			long time = getTime(site);
			if (time <= 0) {
				continue;
			}

			// Match the same offset handling as canVoteSite()
			LocalDateTime lastVote = LocalDateTime.ofInstant(Instant.ofEpochMilli(time), ZoneId.systemDefault())
					.plusHours(plugin.getOptions().getTimeHourOffSet());

			if (lastVote.toLocalDate().equals(today)) {
				count++;
			}
		}

		return count;
	}

	/**
	 * Checks if the user has a percentage of the total votes.
	 *
	 * @param top        the top voter category
	 * @param percentage the percentage of the total votes
	 * @param time       the specific time
	 * @return true if the user has the percentage of the total votes, false
	 *         otherwise
	 */
	public boolean hasPercentageTotal(TopVoter top, double percentage, LocalDateTime time) {
		int total = getTotal(top, time);
		switch (top) {
		case Daily:
			return (double) total / (double) plugin.getVoteSiteManager().getVoteSitesEnabled().size()
					* 100 > percentage;
		case Monthly:
			return total / ((double) plugin.getVoteSiteManager().getVoteSitesEnabled().size()
					* time.getMonth().length(false)) * 100 > percentage;
		case Weekly:
			return total / ((double) plugin.getVoteSiteManager().getVoteSitesEnabled().size() * 7) * 100 > percentage;
		default:
			return false;
		}
	}

	/**
	 * Checks if the user is ignored for top voter.
	 *
	 * @return true if the user is ignored for top voter, false otherwise
	 */
	public boolean isTopVoterIgnore() {
		return getUserData().getBoolean("TopVoterIgnore");
	}

	/**
	 * Gives login rewards to the user.
	 */
	public void loginRewards() {
		if (plugin.getRewardHandler().hasRewards(plugin.getSpecialRewardsConfig().getData(), "LoginRewards")) {
			new RewardBuilder(plugin.getSpecialRewardsConfig().getData(), "LoginRewards").send(this);
		}
	}

	/** Storage preparation stays on its caller; AdvancedCore owns platform reward scheduling. */
	public CompletionStage<Void> loginRewardsAsync() {
		if (!plugin.getRewardHandler().hasRewards(plugin.getSpecialRewardsConfig().getData(), "LoginRewards")) {
			return CompletableFuture.completedFuture(null);
		}
		return new RewardBuilder(plugin.getSpecialRewardsConfig().getData(), "LoginRewards").sendAsync(this);
	}

	/**
	 * Gives logout rewards to the user.
	 */
	public void logoutRewards() {
		if (plugin.getRewardHandler().hasRewards(plugin.getSpecialRewardsConfig().getData(), "LogoutRewards")) {
			new RewardBuilder(plugin.getSpecialRewardsConfig().getData(), "LogoutRewards").send(this);
		}
	}

	/**
	 * Merges the provided data with the current data.
	 *
	 * @param toAdd the data to add
	 */
	public void mergeData(HashMap<String, DataValue> toAdd) {
		HashMap<String, DataValue> currentData = getData().getValues();
		HashMap<String, DataValue> newData = new HashMap<>();

		for (TopVoter top : TopVoter.values()) {
			if (toAdd.containsKey(top.getColumnName()) && currentData.containsKey(top.getColumnName())) {
				newData.put(top.getColumnName(), new DataValueInt(
						currentData.get(top.getColumnName()).getInt() + toAdd.get(top.getColumnName()).getInt()));
			}
		}

		if (newData.size() > 0) {
			getData().setValues(newData);
		}
	}

	/** Legacy admission-only API; use offVoteAsync for dependent work. */
	public void offVote() {
		if (!plugin.getOptions().isProcessRewards()) return;
		Player player = getPlayer();
		if (!plugin.getOptions().isOnlineMode()) player = Bukkit.getPlayer(getPlayerName());
		offVoteAndThen(player, () -> { });
	}

	/**
	 * Capture permission on the player owner, then replay on the storage worker.
	 * Completion means durable replay finished, including an empty/disabled no-op.
	 * A retired player is skipped without touching its entity from a global fallback.
	 */
	public CompletionStage<Void> offVoteAsync(Player player) {
		if (!plugin.getOptions().isProcessRewards() || player == null) {
			return CompletableFuture.completedFuture(null);
		}
		CompletableFuture<Void> confirmed = new CompletableFuture<>();
		plugin.getOfflineVoteOwnerHandoffs().submit(confirmed, begin ->
				BukkitCompletionScheduler.run(plugin, player, () -> {
			if (!begin.getAsBoolean()) return;
			try {
				if (!player.isOnline()) {
					confirmed.complete(null);
					return;
				}
				boolean ignored = player.hasPermission("VotingPlugin.TopVoter.Ignore");
				plugin.getUserManager().getDataManager().getTimer().execute(() -> {
					try {
						cache();
						offVoteWithCapturedTopVoterIgnoreAsync(ignored, () -> { }, true).whenComplete((value, failure) -> {
							if (failure == null) confirmed.complete(null);
							else confirmed.completeExceptionally(failure);
						});
					} catch (RuntimeException | Error failure) {
						confirmed.completeExceptionally(failure);
					}
				});
			} catch (RuntimeException | Error failure) {
				confirmed.completeExceptionally(failure);
			}
		}, () -> { if (begin.getAsBoolean()) confirmed.complete(null); }, () -> {
			if (begin.getAsBoolean()) confirmed.completeExceptionally(
					new IllegalStateException("Offline replay owner scheduling rejected"));
		}));
		return confirmed;
	}

	/** Dependent work always returns to storage, even for a no-op replay. */
	public void offVoteAndThen(Player player, Runnable continuation) {
		offVoteAsync(player).whenComplete((ignored, failure) -> {
			if (failure != null) {
				plugin.getLogger().warning("Offline vote replay remains pending for " + getUUID() + ": " + failure);
				return;
			}
			try {
				plugin.getUserManager().getDataManager().getTimer().execute(continuation);
			} catch (RuntimeException rejected) {
				plugin.getLogger().warning("Offline replay continuation rejected for " + getUUID() + ": " + rejected);
			}
		});
	}

	/**
	 * Legacy void entry point: enqueue durable replay on the storage worker.
	 * Returning means admission, not completed reward delivery. Never wait on a
	 * platform thread or clear a queue before the reward completion protocol.
	 */
	public void offVoteWithCapturedTopVoterIgnore(boolean currentTopVoterIgnore) {
		if (!plugin.getOptions().isProcessRewards()) return;
		offVoteWithCapturedTopVoterIgnoreAndThen(currentTopVoterIgnore, () -> { });
	}

	/**
	 * Schedules legacy replay and invokes the continuation only after the durable
	 * replay completion. The continuation runs on the storage worker.
	 */
	public void offVoteWithCapturedTopVoterIgnoreAndThen(boolean currentTopVoterIgnore, Runnable continuation) {
		plugin.getUserManager().getDataManager().getTimer().execute(() -> {
			try {
				cache();
				offVoteWithCapturedTopVoterIgnoreAsync(currentTopVoterIgnore)
						.whenComplete((ignored, failure) -> {
							if (failure != null) {
								plugin.getLogger().warning("Offline vote replay remains pending for "
										+ getUUID() + ": " + failure);
							} else {
								continuation.run();
							}
						});
			} catch (RuntimeException failure) {
				plugin.getLogger().warning("Offline vote replay could not start for " + getUUID() + ": " + failure);
			}
		});
	}

	/**
	 * Process the next offline-reward batch on the storage worker. The original
	 * queue and a durable pending snapshot remain available until both reward
	 * delivery and a confirmed worker-side commit succeed. No Bukkit-affecting
	 * reward facade runs synchronously on the storage worker.
	 */
	public CompletionStage<Void> offVoteWithCapturedTopVoterIgnoreAsync(boolean currentTopVoterIgnore) {
		return offVoteWithCapturedTopVoterIgnoreAsync(currentTopVoterIgnore, () -> { });
	}

	/**
	 * The callback marks the first possible nontransactional reward effect.
	 * Reads/cache misses before this point remain retryable in ordered VoteUpdate.
	 */
	public CompletionStage<Void> offVoteWithCapturedTopVoterIgnoreAsync(boolean currentTopVoterIgnore,
			Runnable beforeRewardEffects) {
		return offVoteWithCapturedTopVoterIgnoreAsync(currentTopVoterIgnore, beforeRewardEffects, false);
	}

	/** Login/hook dependents may await the existing batch without starting another reward chain. */
	private CompletionStage<Void> offVoteWithCapturedTopVoterIgnoreAsync(boolean currentTopVoterIgnore,
			Runnable beforeRewardEffects, boolean joinExisting) {
		if (!plugin.getOptions().isProcessRewards()) return CompletableFuture.completedFuture(null);
		String uuid = getUUID();
		CompletableFuture<Void> confirmed = new CompletableFuture<>();
		synchronized (IN_FLIGHT_OFFLINE_VOTE_REWARDS) {
			if (offlineVoteBulkClearActive) {
				return CompletableFuture.failedFuture(new IllegalStateException("Offline-vote bulk clear is active"));
			}
			CompletableFuture<Void> existing = IN_FLIGHT_OFFLINE_VOTE_REWARDS.putIfAbsent(uuid, confirmed);
			if (existing != null) {
				// A dependent stage cannot cancel or complete the owning replay's future.
				return joinExisting ? existing.thenApply(ignored -> null)
						: CompletableFuture.failedFuture(new IllegalStateException(
								"Offline-vote reward batch is still running for " + uuid));
			}
		}
		confirmed.whenComplete((ignored, failure) -> IN_FLIGHT_OFFLINE_VOTE_REWARDS.remove(uuid, confirmed));
		try {
			if (isTopVoterIgnore() != currentTopVoterIgnore) setTopVoterIgnore(currentTopVoterIgnore);
			if (!getPendingOfflineVoteRewardBatch().isEmpty()) {
				beforeRewardEffects.run();
				throw new IllegalStateException("Earlier offline-vote rewards require reconciliation for " + uuid);
			}
			ArrayList<String> offlineVotes = new ArrayList<>(getOfflineVotes());
			if (offlineVotes.isEmpty()) {
				confirmed.complete(null);
				return confirmed;
			}
			getUserData().setStringList(OFFLINE_VOTES_REWARD_PENDING_KEY, new ArrayList<>(offlineVotes), false);
			beforeRewardEffects.run();

			CompletionStage<Void> rewards = plugin.getRewardHandler().giveRewardAsync(this,
					plugin.getSpecialRewardsConfig().getData(),
					plugin.getSpecialRewardsConfig().getAnySiteRewardsPath(),
					new RewardOptions().setOnline(false)
							.addPlaceholder("votes", Integer.toString(offlineVotes.size())));
			if (rewards == null) throw new IllegalStateException("Missing offline reward completion");
			for (String name : offlineVotes) {
				VoteSite site = plugin.getVoteSiteManager().resolveVoteSite(name, true);
				if (site != null) {
					plugin.debug("Giving offline site reward: " + name);
					rewards = rewards.thenCompose(ignored -> site.giveRewardsAsync(this, false, false));
				} else {
					plugin.debug("Site doesn't exist: " + name);
				}
			}

			rewards.whenComplete((ignored, failure) -> {
				if (failure != null) {
					confirmed.completeExceptionally(failure);
					return;
				}
				try {
					plugin.getUserManager().getDataManager().getTimer().execute(() -> {
						try {
							cache();
							ArrayList<String> current = getOfflineVotes();
							if (current.size() < offlineVotes.size()
									|| !current.subList(0, offlineVotes.size()).equals(offlineVotes)
									|| !getPendingOfflineVoteRewardBatch().equals(offlineVotes)) {
								throw new IllegalStateException(
										"Offline reward batch changed before confirmation for " + uuid);
							}
							ArrayList<String> remaining = new ArrayList<>(
									current.subList(offlineVotes.size(), current.size()));
							// A crash between flushes leaves the pending recovery fence.
							// Flush both columns as ONE storage transaction. No crash
							// window may expose a cleared queue with its old pending marker.
							commitDeliveredOfflineVoteBatch(remaining);
							confirmed.complete(null);
						} catch (RuntimeException | Error commitFailure) {
							confirmed.completeExceptionally(commitFailure);
						}
					});
				} catch (RuntimeException | Error submissionFailure) {
					confirmed.completeExceptionally(submissionFailure);
				}
			});
			return confirmed;
		} catch (RuntimeException | Error failure) {
			confirmed.completeExceptionally(failure);
			return confirmed;
		}
	}

	/**
	 * Atomically finish a delivered offline-reward batch on the user-data worker.
	 * AdvancedCore's setValues sends one registered-column write transaction
	 * (including MySQL/SQLite) instead of two independently committed setters.
	 */
	private void commitDeliveredOfflineVoteBatch(ArrayList<String> remaining) {
		HashMap<String, DataValue> updates = new HashMap<>();
		updates.put("OfflineVotes", new DataValueString(String.join("%line%", remaining)));
		updates.put(OFFLINE_VOTES_REWARD_PENDING_KEY, new DataValueString(""));
		getUserData().setValues(updates);
	}

	/** Storage-worker-only snapshot for previewing/reconciling an ambiguous grant. */
	public ArrayList<String> getPendingOfflineVoteRewardBatch() {
		return getUserData().getStringList(OFFLINE_VOTES_REWARD_PENDING_KEY);
	}

	/** Check local in-flight effects before authorizing manual reconciliation. */
	public boolean isOfflineVoteRewardReplayActive() {
		return IN_FLIGHT_OFFLINE_VOTE_REWARDS.containsKey(getUUID());
	}

	/**
	 * Explicitly reconcile a state-bound, audited offline-reward batch.
	 * "delivered" removes the original prefix, "retry" leaves it queued, and
	 * "already-cleared" clears only an orphaned marker after the prefix was
	 * previously removed. Never infer delivery from elapsed time or a restart.
	 *
	 * <p>Invoke only on the user-data worker, after a fresh cache population.</p>
	 */
	public void reconcileOfflineVoteRewardBatch(List<String> expectedPending, List<String> expectedQueued,
			String resolution) {
		if (isOfflineVoteRewardReplayActive()) {
			throw new IllegalStateException("Offline rewards are still active for " + getUUID());
		}
		ArrayList<String> pending = getPendingOfflineVoteRewardBatch();
		ArrayList<String> queued = getOfflineVotes();
		if (pending.isEmpty() || !pending.equals(expectedPending) || !queued.equals(expectedQueued)) {
			throw new IllegalStateException("Offline reward recovery state changed; preview again");
		}
		boolean prefixMatches = queued.size() >= pending.size()
				&& queued.subList(0, pending.size()).equals(pending);
		if ("delivered".equalsIgnoreCase(resolution)) {
			if (!prefixMatches) throw new IllegalStateException("Delivered prefix no longer matches stored queue");
			commitDeliveredOfflineVoteBatch(new ArrayList<>(
					queued.subList(pending.size(), queued.size())));
			return;
		} else if ("retry".equalsIgnoreCase(resolution)) {
			if (!prefixMatches) throw new IllegalStateException("Retry prefix no longer matches stored queue");
			// The operator has checked that no external effects were delivered.
		} else if ("already-cleared".equalsIgnoreCase(resolution)) {
			if (prefixMatches) throw new IllegalStateException(
					"Original votes still look queued; use delivered after verifying effects");
		} else {
			throw new IllegalArgumentException("Unknown recovery resolution");
		}
		getUserData().setStringList(OFFLINE_VOTES_REWARD_PENDING_KEY, new ArrayList<>(), false);
	}

	/**
	 * Processes a player vote.
	 *
	 * @param voteSite the vote site
	 * @param online   whether the player is online
	 * @param bungee   whether to use bungee
	 */
	public void playerVote(VoteSite voteSite, boolean online, boolean bungee) {
		voteSite.giveRewards(this, online, bungee);
	}

	/**
	 * Removes points from the user.
	 * MySQL calls on platform-owned threads are queued in storage-worker order.
	 * Their boolean result is a cached prediction, not proof of a committed debit;
	 * use the completion overload for a confirmed result.
	 *
	 * @param points the number of points to remove
	 * @return committed success for synchronous worker calls, otherwise a cached prediction
	 */
	public boolean removePoints(int points) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) return sharedPoints.remove(this, points, deferMysqlPointMutation());
		if (getPoints() >= points) {
			setPoints(getPoints() - points);
			return true;
		}
		return false;
	}

	/**
	 * Removes points from the user asynchronously.
	 * Platform-owned MySQL callers always defer, even when async is false.
	 * A deferred call returns a cached prediction; use completion for confirmation.
	 *
	 * @param points the number of points to remove
	 * @param async  whether to remove the points asynchronously
	 * @return committed success for synchronous worker calls, otherwise a cached prediction
	 */
	public boolean removePoints(int points, boolean async) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) return sharedPoints.remove(this, points, async || deferMysqlPointMutation());
		if (getPoints() >= points) {
			setPoints(getPoints() - points, async);
			return true;
		}
		return false;
	}

	/** Removes points without performing shared-database I/O on the caller thread. */
	public void removePoints(int points, Consumer<Boolean> completion) {
		removePointsOutcome(points, outcome -> completion.accept(outcome == SharedMysqlPointMutator.MutationOutcome.CONFIRMED));
	}

	void removePointsOutcome(int points, Consumer<SharedMysqlPointMutator.MutationOutcome> completion) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (!sharedPoints.usesMysqlPointMutations()) {
			completion.accept(removePoints(points) ? SharedMysqlPointMutator.MutationOutcome.CONFIRMED
					: SharedMysqlPointMutator.MutationOutcome.REJECTED);
			return;
		}
		Player player = getPlayer();
		String pointsColumn = getPointsPath();
		UUID pointUuid = getJavaUUID();
		var pointPlaceholders = plugin.getPlaceholders();
		pointPlaceholders.beginSharedPointDebit(pointUuid);
		java.util.concurrent.atomic.AtomicBoolean fenceFinished = new java.util.concurrent.atomic.AtomicBoolean();
		java.util.function.BiConsumer<Boolean, Boolean> finishFence = (known, trustworthy) -> {
			if (fenceFinished.compareAndSet(false, true)) {
				pointPlaceholders.finishSharedPointDebit(pointUuid, known, trustworthy);
			}
		};
		try {
			String operationId = "remove-points/" + UUID.randomUUID();
			plugin.getTimer().execute(() -> {
				SharedMysqlPointMutator.MutationOutcome outcome = SharedMysqlPointMutator.MutationOutcome.INDETERMINATE;
				boolean trustworthy = false;
				try {
					SharedMysqlPointMutator.AddResult result = sharedPoints.removeCommittedFromColumn(this,
							points, operationId, pointsColumn);
					outcome = result.outcome();
					if (outcome == SharedMysqlPointMutator.MutationOutcome.CONFIRMED) {
						sharedPoints.acknowledgePointAdditionNow(operationId);
					}
					var caches = plugin.getUserManager().getDataManager().getUserDataCache();
					var cache = caches.get(pointUuid);
					if (cache != null) synchronized (cache) {
						trustworthy = result.sourceRefreshed()
								&& outcome != SharedMysqlPointMutator.MutationOutcome.INDETERMINATE
								&& plugin.getPlaceholders() == pointPlaceholders && plugin.isEnabled()
								&& pointsColumn.equals(getPointsPath())
								&& caches.get(pointUuid) == cache && cache.hasPublishedStorageSnapshot();
					}
				} catch (RuntimeException failure) {
					outcome = SharedMysqlPointMutator.MutationOutcome.INDETERMINATE;
					plugin.debug(failure);
				} finally {
					finishFence.accept(outcome != SharedMysqlPointMutator.MutationOutcome.INDETERMINATE, trustworthy);
				}
				SharedMysqlPointMutator.MutationOutcome completed = outcome;
				BukkitCompletionScheduler.run(plugin, player, () -> {
					if (plugin.isEnabled() && plugin.getPlaceholders() == pointPlaceholders) completion.accept(completed);
				});
			});
		} catch (RuntimeException rejected) {
			finishFence.accept(true, false);
			plugin.debug(rejected);
			BukkitCompletionScheduler.run(plugin, player,
					() -> {
						if (plugin.isEnabled() && plugin.getPlaceholders() == pointPlaceholders)
							completion.accept(SharedMysqlPointMutator.MutationOutcome.INDETERMINATE);
					});
		}
	}

	/**
	 * Atomically transfers points to another user when points are shared through
	 * MySQL, reporting completion on the Bukkit thread.
	 *
	 * @param target recipient
	 * @param points positive number of points
	 * @param completion whether the transfer completed
	 */
	public void transferPoints(VotingPluginUser target, int points, Consumer<Boolean> completion) {
		transferPointsWithResult(target, points, result -> completion.accept(completesLegacyTransfer(result)));
	}

	/**
	 * Legacy callers must not retry an indeterminate transfer: its approval hook
	 * has run and its durable journal row is retained for reconciliation.
	 */
	static boolean completesLegacyTransfer(PointTransferResult result) {
		return result == PointTransferResult.SUCCESS || result == PointTransferResult.PENDING_CONFIRMATION;
	}

	/**
	 * Transfers points and reports whether a failed transfer was caused by a
	 * conditional debit or by cancellation/availability.
	 */
	public void transferPointsWithResult(VotingPluginUser target, int points, Consumer<PointTransferResult> completion) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) {
			sharedPoints.transferWithBukkitApproval(this, target, points, ignored -> {
					PlayerReceivePointsEvent receiveEvent = new PlayerReceivePointsEvent(target, points, false);
					Bukkit.getPluginManager().callEvent(receiveEvent);
					return receiveEvent.isCancelled() ? null : receiveEvent.getPoints();
				}, completion);
			return;
		}
		boolean transferred = removePoints(points);
		if (transferred) {
			target.addPoints(points);
		}
		completion.accept(transferred ? PointTransferResult.SUCCESS : PointTransferResult.INSUFFICIENT_POINTS);
	}

	/**
	 * Resets the last voted time for all vote sites.
	 */
	public void resetLastVoted() {
		HashMap<VoteSite, Long> map = getLastVotes();
		for (Entry<VoteSite, Long> e : map.entrySet()) {
			e.setValue(0l);
		}
		setLastVotes(map);
	}

	/**
	 * Resets the last voted time for a specific vote site.
	 *
	 * @param site the vote site
	 */
	public void resetLastVoted(VoteSite site) {
		HashMap<VoteSite, Long> map = getLastVotes();
		map.put(site, 0l);
		setLastVotes(map);
	}

	/**
	 * Resets the total votes for a specific top voter category.
	 *
	 * @param topVoter the top voter category
	 */
	public void resetTotals(TopVoter topVoter) {
		setTotal(topVoter, 0);
	}

	/**
	 * Sends vote effects to the user.
	 *
	 * @param online whether the user is online
	 */
	public void sendVoteEffects(boolean online) {
		plugin.getRewardHandler().giveReward(this, plugin.getSpecialRewardsConfig().getData(),
				plugin.getSpecialRewardsConfig().getAnySiteRewardsPath(),
				new RewardOptions().setOnline(online).addPlaceholder("votes", "1"));
	}

	/**
	 * Sets the all-time total votes.
	 *
	 * @param allTimeTotal the all-time total votes
	 * @deprecated Use setTotal(TopVoter.AllTime, allTimeTotal) instead
	 */
	@Deprecated
	public void setAllTimeTotal(int allTimeTotal) {
		setTotal(TopVoter.AllTime, allTimeTotal);
	}

	/**
	 * Sets the best day vote streak.
	 *
	 * @param streak the best day vote streak
	 */
	@Deprecated
	public void setBestDayVoteStreak(int streak) {
		getData().setInt("BestDayVoteStreak", streak);
	}

	/**
	 * Sets the best month vote streak.
	 *
	 * @param streak the best month vote streak
	 */
	@Deprecated
	public void setBestMonthVoteStreak(int streak) {
		getData().setInt("BestMonthVoteStreak", streak);
	}

	/**
	 * Sets the best week vote streak.
	 *
	 * @param streak the best week vote streak
	 */
	@Deprecated
	public void setBestWeekVoteStreak(int streak) {
		getData().setInt("BestWeekVoteStreak", streak);
	}

	/**
	 * Sets the cooldown check.
	 *
	 * @param coolDownCheck whether the cooldown check is enabled
	 */
	public void setCoolDownCheck(boolean coolDownCheck) {
		getData().setBoolean(getCoolDownCheckPath(), coolDownCheck);
	}

	/**
	 * Sets the cooldown check for all vote sites.
	 *
	 * @param coolDownChecks the cooldown checks for all vote sites
	 */
	public void setCoolDownCheckSite(HashMap<String, Boolean> coolDownChecks) {
		ArrayList<String> data = new ArrayList<>();
		for (Entry<String, Boolean> entry : coolDownChecks.entrySet()) {
			String str = entry.getKey() + "//" + entry.getValue().toString();
			data.add(str);
		}
		getUserData().setStringList(getCoolDownCheckSitePath(), data);
	}

	/**
	 * Sets the cooldown check for a specific vote site.
	 *
	 * @param site  the vote site
	 * @param value whether the cooldown check is enabled
	 */
	public void setCoolDownCheckSite(VoteSite site, boolean value) {
		HashMap<String, Boolean> coolDownChecks = getCoolDownCheckSiteList();
		coolDownChecks.put(site.getKey(), Boolean.valueOf(value));
		setCoolDownCheckSite(coolDownChecks);
	}

	/**
	 * Sets the daily total votes.
	 *
	 * @param total the daily total votes
	 * @deprecated Use setTotal(TopVoter.Daily, total) instead
	 */
	@Deprecated
	public void setDailyTotal(int total) {
		setTotal(TopVoter.Daily, total);
	}

	/**
	 * Sets the day vote streak.
	 *
	 * @param streak the day vote streak
	 */
	@Deprecated
	public void setDayVoteStreak(int streak) {
		getData().setInt("DayVoteStreak", streak);
		if (getBestDayVoteStreak() < streak) {
			setBestDayVoteStreak(streak);
		}
	}

	/**
	 * Sets the last update time for the day vote streak.
	 *
	 * @param time the last update time for the day vote streak
	 */
	@Deprecated
	public void setDayVoteStreakLastUpdate(long time) {
		getData().setString("DayVoteStreakLastUpdate", "" + time);
	}

	/**
	 * Sets whether the broadcast is disabled.
	 *
	 * @param value true to disable the broadcast, false otherwise
	 */
	public void setDisableBroadcast(boolean value) {
		getUserData().setBoolean("DisableBroadcast", value);
	}

	/**
	 * Sets the day when the user has gotten all sites.
	 *
	 * @param day the day when the user has gotten all sites
	 */
	public void setGottenAllSitesDay(int day) {
		getData().setInt(plugin.getVotingPluginUserManager().getGottenAllSitesDayPath(), day);
	}

	/**
	 * Sets the day when the user has gotten almost all sites.
	 *
	 * @param day the day when the user has gotten almost all sites
	 */
	public void setGottenAlmostAllSitesDay(int day) {
		getData().setInt(plugin.getVotingPluginUserManager().getGottenAlmostAllSitesDayPath(), day);
	}

	/**
	 * Sets the highest daily total votes.
	 *
	 * @param total the highest daily total votes
	 */
	public void setHighestDailyTotal(int total) {
		getData().setInt("HighestDailyTotal", total);
	}

	/**
	 * Sets the highest monthly total votes.
	 *
	 * @param total the highest monthly total votes
	 */
	public void setHighestMonthlyTotal(int total) {
		getData().setInt("HighestMonthlyTotal", total);
	}

	/**
	 * Sets the highest weekly total votes.
	 *
	 * @param total the highest weekly total votes
	 */
	public void setHighestWeeklyTotal(int total) {
		getData().setInt("HighestWeeklyTotal", total);
	}

	/**
	 * Sets the total votes for the last month.
	 *
	 * @param total the total votes for the last month
	 */
	public void setLastMonthTotal(int total) {
		getData().setInt("LastMonthTotal", total);
	}

	/**
	 * Sets the last votes for each vote site.
	 *
	 * @param lastVotes a map of vote sites and the last vote time
	 */
	public void setLastVotes(HashMap<VoteSite, Long> lastVotes) {
		ArrayList<String> data = new ArrayList<>();
		for (Entry<VoteSite, Long> entry : lastVotes.entrySet()) {
			String str = entry.getKey().getKey() + "//" + entry.getValue().longValue();
			data.add(str);
		}
		getUserData().setStringList("LastVotes", data);
	}

	/**
	 * Sets the total votes for the month.
	 *
	 * @param total the total votes for the month
	 * @deprecated Use setTotal(TopVoter.Monthly, total) instead
	 */
	@Deprecated
	public void setMonthTotal(int total) {
		setTotal(TopVoter.Monthly, total);
	}

	/**
	 * Sets the month vote streak.
	 *
	 * @param streak the month vote streak
	 */
	@Deprecated
	public void setMonthVoteStreak(int streak) {
		getData().setInt("MonthVoteStreak", streak);
		if (getBestMonthVoteStreak() < streak) {
			setBestMonthVoteStreak(streak);
		}
	}

	/**
	 * Sets the list of offline votes.
	 *
	 * @param offlineVotes the list of offline votes
	 */
	public void setOfflineVotes(ArrayList<String> offlineVotes) {
		ArrayList<String> pending = getPendingOfflineVoteRewardBatch();
		if ((!pending.isEmpty() && (offlineVotes.size() < pending.size()
				|| !offlineVotes.subList(0, pending.size()).equals(pending)))
				|| (pending.isEmpty() && isOfflineVoteRewardReplayActive())) {
			throw new IllegalStateException("Offline rewards are active or require reconciliation for "
					+ getUUID() + "; use /av OfflineVoteRecovery before replacing the queue");
		}
		getUserData().setStringList("OfflineVotes", offlineVotes);
	}

	private boolean deferMysqlPointMutation() {
		return plugin.getUserManager().getDataManager().mustDeferSharedStorageAccess();
	}

	/**
	 * Sets points, deferring MySQL writes from platform-owned threads. Use the
	 * storage-aware completion API when a confirmed balance is required.
	 * @param value the number of points
	 */
	public void setPoints(int value) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) {
			if (!sharedPoints.set(this, value, deferMysqlPointMutation())) {
				throw new IllegalStateException("Point mutation storage worker is unavailable");
			}
		} else {
			getUserData().setInt(getPointsPath(), value, false);
		}
	}

	/**
	 * Sets the points of the user asynchronously.
	 *
	 * @param value the number of points
	 * @param async whether to set the points asynchronously
	 */
	public void setPoints(int value, boolean async) {
		SharedMysqlPointMutator sharedPoints = new SharedMysqlPointMutator(plugin);
		if (sharedPoints.usesMysqlPointMutations()) {
			if (!sharedPoints.set(this, value, async || deferMysqlPointMutation())) {
				throw new IllegalStateException("Point mutation storage worker is unavailable");
			}
		} else {
			getUserData().setInt(getPointsPath(), value, false, async);
		}
	}

	/**
	 * Sets the current time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 */
	public void setTime(VoteSite voteSite) {
		setTime(voteSite, LocalDateTime.now().atZone(ZoneId.systemDefault()).toInstant().toEpochMilli());
	}

	/**
	 * Sets the specified time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @param time     the time to set
	 */
	public void setTime(VoteSite voteSite, Long time) {
		HashMap<VoteSite, Long> lastVotes = getLastVotes();
		if (lastVotes != null && lastVotes.containsKey(voteSite)) {
			if (lastVotes.get(voteSite).longValue() == time.longValue()) {
				plugin.debug("Not setting last vote time for " + voteSite.getKey() + ", already set to " + time);
				return;
			}
		}
		lastVotes.put(voteSite, time);
		setLastVotes(lastVotes);
	}

	/**
	 * Sets whether the user is ignored for top voter.
	 *
	 * @param topVoterIgnore true to ignore the user for top voter, false otherwise
	 */
	public void setTopVoterIgnore(boolean topVoterIgnore) {
		getUserData().setString("TopVoterIgnore", "" + topVoterIgnore);
	}

	/**
	 * Sets the total votes for the specified top voter category.
	 *
	 * @param top   the top voter category
	 * @param value the total votes to set
	 */
	public void setTotal(TopVoter top, int value) {
		switch (top) {
		case AllTime:
			getUserData().setInt("AllTimeTotal", value);
			break;
		case Daily:
			getUserData().setInt("DailyTotal", value);
			break;
		case Monthly:
			if (plugin.getConfigFile().isLimitMonthlyVotes()) {
				LocalDateTime time = plugin.getTimeChecker().getTime();
				int days = time.getDayOfMonth();
				if (value >= days * plugin.getVoteSiteManager().getVoteSitesEnabled().size()) {
					value = days * plugin.getVoteSiteManager().getVoteSitesEnabled().size();
				}
			}
			getData().setInt("MonthTotal", value);
			if (plugin.getConfigFile().isStoreMonthTotalsWithDate()) {
				getData().setInt(plugin.getVotingPluginUserManager().getMonthTotalsWithDatePath(), value);
			}
			break;
		case Weekly:
			getUserData().setInt("WeeklyTotal", value);
			break;
		default:
			break;
		}
	}

	/**
	 * Sets the number of votes for the vote party.
	 *
	 * @param value the number of votes to set
	 */
	public void setVotePartyVotes(int value) {
		getUserData().setInt("VotePartyVotes", value);
	}

	/**
	 * Sets the vote shop identifier limit.
	 *
	 * @param identifier the identifier for the vote shop
	 * @param value      the limit to set
	 */
	public void setVoteShopIdentifierLimit(String identifier, int value) {
		String path = "VoteShopLimit" + identifier;
		// VoteShopLimit columns are not server-suffixed, even when points are. On
		// MySQL, always make their writes direct: an asynchronous absolute cache
		// write can otherwise land after a journalled reset (or a PerServerPoints
		// mode change) and restore a stale period's limit. Non-MySQL storage keeps
		// its established queued-write behavior.
		boolean queue = plugin == null || !UserStorage.MYSQL.equals(plugin.getStorageType());
		getData().setInt(path, value, queue);
	}

	private boolean usesSharedMysqlPoints() {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType())
				&& !plugin.getBungeeSettings().isPerServerPoints();
	}

	/**
	 * Sets the weekly total votes.
	 *
	 * @param total the weekly total votes
	 * @deprecated Use setTotal(TopVoter.Weekly, total) instead
	 */
	@Deprecated
	public void setWeeklyTotal(int total) {
		setTotal(TopVoter.Weekly, total);
	}

	/**
	 * Sets the week vote streak.
	 *
	 * @param streak the week vote streak
	 */
	@Deprecated
	public void setWeekVoteStreak(int streak) {
		getData().setInt("WeekVoteStreak", streak);
		if (getBestWeekVoteStreak() < streak) {
			setBestWeekVoteStreak(streak);
		}
	}

	/**
	 * Checks if the user should be reminded.
	 *
	 * @return true if the user should be reminded, false otherwise
	 */
	public boolean shouldBeReminded() {
		Player player = getPlayer();
		if (player != null) {
			if (player.hasPermission("VotingPlugin.NoRemind")) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Gets the last vote date for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @return the last vote date as a string
	 * @deprecated Use getTime(VoteSite) instead
	 */
	@Deprecated
	public String voteCommandLastDate(VoteSite voteSite) {
		long time = getTime(voteSite);
		if (time > 0) {
			Date date = new Date(time);
			String timeString = new SimpleDateFormat(plugin.getConfigFile().getFormatTimeFormat()).format(date);
			if (MessageAPI.containsIgnorecase(timeString, "YamlConfiguration")) {
				plugin.getLogger().warning("Detected issue parsing time, check time format");
			}
			return timeString;
		}
		return "";
	}

	/**
	 * Gets the duration since the last vote for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @return the duration since the last vote as a string
	 */
	public String voteCommandLastDuration(VoteSite voteSite) {
		long time = getTime(voteSite);
		if (time > 0) {
			LocalDateTime now = LocalDateTime.now();
			LocalDateTime lastVote = LocalDateTime.ofInstant(Instant.ofEpochMilli(time), ZoneId.systemDefault());

			Duration dur = Duration.between(lastVote, now);

			long diffSecond = dur.getSeconds();
			int diffDays = (int) (diffSecond / 60 / 60 / 24);
			int diffHours = (int) (diffSecond / 60 / 60 - diffDays * 24);
			int diffMinutes = (int) (diffSecond / 60 - diffHours * 60 - diffDays * 24 * 60);
			int diffSeconds = (int) (diffSecond - diffMinutes * 60 - diffHours * 60 * 60 - diffDays * 24 * 60 * 60);

			String info = "";
			if (diffDays == 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsDay()), "amount", "" + diffDays);
				info += " ";
			} else if (diffDays > 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsDays()), "amount", "" + diffDays);
				info += " ";
			}

			if (diffHours == 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsHour()), "amount", "" + diffHours);
				info += " ";
			} else if (diffHours > 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsHours()), "amount", "" + diffHours);
				info += " ";
			}

			if (diffMinutes == 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsMinute()), "amount", "" + diffMinutes);
				info += " ";
			} else if (diffMinutes > 1) {
				info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
						plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
						plugin.getConfigFile().getFormatTimeFormatsMinutes()), "amount", "" + diffMinutes);
				info += " ";
			}

			if (plugin.getConfigFile().isFormatCommandsVoteLastIncludeSeconds()) {
				if (diffSeconds == 1) {
					info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
							plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
							plugin.getConfigFile().getFormatTimeFormatsSecond()), "amount", "" + diffSeconds);
				} else {
					info += PlaceholderUtils.replacePlaceHolder(PlaceholderUtils.replacePlaceHolder(
							plugin.getConfigFile().getFormatCommandsVoteLastTimeFormat(), "TimeType",
							plugin.getConfigFile().getFormatTimeFormatsSeconds()), "amount", "" + diffSeconds);
				}
			}

			info = PlaceholderUtils.replacePlaceHolder(plugin.getConfigFile().getFormatCommandsVoteLastLastVoted(),
					"times", info);

			return info;
		}
		return plugin.getConfigFile().getFormatCommandsVoteLastNeverVoted();
	}

	/**
	 * Gets the last vote date and duration for the specified vote site for the GUI.
	 *
	 * @param voteSite the vote site
	 * @return the last vote date and duration as a string for the GUI
	 */
	public String voteCommandLastGUILine(VoteSite voteSite) {
		String timeString = voteCommandLastDate(voteSite);
		String timeSince = voteCommandLastDuration(voteSite);

		HashMap<String, String> placeholders = new HashMap<>();
		placeholders.put("time", timeString);
		placeholders.put("SiteName", voteSite.getDisplayName());
		placeholders.put("timesince", timeSince);

		return PlaceholderUtils.replacePlaceHolder(plugin.getGui().getChestVoteLastLine(), placeholders);
	}

	/**
	 * Gets the last vote date and duration for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @return the last vote date and duration as a string
	 */
	public String voteCommandLastLine(VoteSite voteSite) {
		String timeString = voteCommandLastDate(voteSite);
		String timeSince = voteCommandLastDuration(voteSite);

		HashMap<String, String> placeholders = new HashMap<>();
		placeholders.put("time", timeString);
		placeholders.put("SiteName", voteSite.getDisplayName());
		placeholders.put("timesince", timeSince);

		return PlaceholderUtils.replacePlaceHolder(plugin.getConfigFile().getFormatCommandsVoteLastLine(),
				placeholders);
	}

	/**
	 * Gets the next available vote time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @return the next available vote time as a string
	 */
	public String voteCommandNextInfo(VoteSite voteSite) {
		return voteCommandNextInfo(voteSite, getTime(voteSite));
	}

	/**
	 * Gets the next available vote time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @param time     the current time
	 * @return the next available vote time as a string
	 */
	public String voteCommandNextInfo(VoteSite voteSite, long time) {
		String info = new String();

		long nextTime = voteNextDurationTime(voteSite, time);
		if (nextTime == 0) {
			info = plugin.getConfigFile().getFormatCommandsVoteNextInfoCanVote();
		} else {
			int diffHours = (int) (nextTime / (60 * 60));
			long diffMinutes = nextTime / 60 - diffHours * 60;

			if (diffHours < 0) {
				diffHours = diffHours * -1;
			}
			if (diffHours >= 24) {
				diffHours = diffHours - 24;
			}
			if (diffMinutes < 0) {
				diffMinutes = diffMinutes * -1;
			}

			String timeMsg = plugin.getConfigFile().getFormatCommandsVoteNextInfoVoteDelayDaily();
			timeMsg = MessageAPI.replaceIgnoreCase(timeMsg, "%hours%", Integer.toString(diffHours));
			timeMsg = MessageAPI.replaceIgnoreCase(timeMsg, "%minutes%", Long.toString(diffMinutes));
			info = timeMsg;
		}

		return info;
	}

	/**
	 * Gets the next available vote duration time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @return the next available vote duration time in seconds
	 */
	public long voteNextDurationTime(VoteSite voteSite) {
		return voteNextDurationTime(voteSite, getTime(voteSite));
	}

	/**
	 * Gets the next available vote duration time for the specified vote site.
	 *
	 * @param voteSite the vote site
	 * @param time     the last vote time (epoch millis)
	 * @return the next available vote duration time in seconds
	 */
	public long voteNextDurationTime(VoteSite voteSite, long time) {
		LocalDateTime now = plugin.getTimeChecker().getTime();

		LocalDateTime lastVote = LocalDateTime.ofInstant(Instant.ofEpochMilli(time), ZoneId.systemDefault())
				.plusHours(plugin.getOptions().getTimeHourOffSet());

		if (!voteSite.isVoteDelayDaily()) {
			ParsedDuration voteDelay = voteSite.getVoteDelay();

			if (time == 0 || voteDelay == null || voteDelay.isEmpty()) {
				return 0;
			}

			// Ignore months, use fixed duration only
			LocalDateTime nextVote = lastVote.plus(Duration.ofMillis(voteDelay.getMillis()));

			if (now.isAfter(nextVote)) {
				return 0;
			}

			return Duration.between(now, nextVote).getSeconds();
		}

		// Daily reset logic (unchanged)
		LocalDateTime resetTime = lastVote.withHour(voteSite.getVoteDelayDailyHour()).withMinute(0).withSecond(0);

		LocalDateTime resetTimeTomorrow = resetTime.plusHours(24);

		if (lastVote.isBefore(resetTime)) {
			if (now.isBefore(resetTime)) {
				return Duration.between(now, resetTime).getSeconds();
			}
		} else {
			if (now.isBefore(resetTimeTomorrow)) {
				return Duration.between(now, resetTimeTomorrow).getSeconds();
			}
		}

		return 0;
	}

	/**
	 * Checks if the vote streak was updated today.
	 *
	 * @param time the current time
	 * @return true if the vote streak was updated today, false otherwise
	 */
	@Deprecated
	public boolean voteStreakUpdatedToday(LocalDateTime time) {
		return MiscUtils.getInstance().getTime(getDayVoteStreakLastUpdate()).getDayOfYear() == time.getDayOfYear();
	}

	public String getVoteStreakState(String columnName) {
		return getData().getString(columnName);
	}

	public void setVoteStreakState(String columnName, String value) {
		getData().setString(columnName, value);
	}

	/**
	 * An asynchronous shared-MySQL point addition exposes a predicted value until
	 * its persistence task commits.  A generic cache clear may dump the cache
	 * first, so remove only that still-current prediction before delegating to the
	 * normal flush-and-clear lifecycle.
	 */
	@Override
	public void clearCache() {
		if (!isCached()) return;
		UserDataCache cache = getCache();
		SharedMysqlCacheReconciler.discardOptimisticPoint(cache, getPointsPath());
		cache.clearCache();
	}

}
