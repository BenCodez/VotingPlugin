package com.bencodez.votingplugin.user;

import java.io.IOException;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;
import java.util.function.IntFunction;

import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.simpleapi.sql.mysql.DbType;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.placeholders.PlaceHolders;
import com.bencodez.votingplugin.util.BukkitCompletionScheduler;

/** Performs point writes that must remain atomic across shared MySQL servers. */
final class SharedMysqlPointMutator {
	/*
	 * An async addition may return a predicted total to its caller before its
	 * atomic database operation begins. UserDataCache is flushable, however, so
	 * that prediction must never be mistaken for an ordinary pending write when
	 * the persistence task drains unrelated cached fields. Keep the identity of
	 * those transient values separately rather than making the persisted cache
	 * format carry an optimistic-write flag.
	 */
	private final VotingPluginMain plugin;

	SharedMysqlPointMutator(VotingPluginMain plugin) {
		this.plugin = plugin;
	}

	boolean applies() {
		return usesSharedMysqlPoints(plugin);
	}

	/**
	 * Point columns live in the MySQL user row for both shared and PerServerPoints
	 * deployments. Ordinary point mutations must therefore bypass queued UserData
	 * writes in either mode; {@link #applies()} remains the narrower shared-points
	 * check used by cross-server journals and transfers.
	 */
	boolean usesMysqlPointMutations() {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType());
	}

	static boolean usesSharedMysqlPoints(VotingPluginMain plugin) {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType())
				&& !plugin.getBungeeSettings().isPerServerPoints();
	}

	/** Existing durable rows must be recovered even after shared points are disabled. */
	static boolean canRecoverSharedMysqlPointJournals(VotingPluginMain plugin) {
		return plugin != null && UserStorage.MYSQL.equals(plugin.getStorageType());
	}

	/**
	 * Recovers a bounded batch immediately and periodically. The executor belongs
	 * to the plugin lifecycle, so no independent task survives shutdown.
	 */
	static void scheduleTransferRecovery(VotingPluginMain plugin) {
		plugin.getTimer().execute(() -> recoverSharedPointJournalsSafely(plugin));
		plugin.getTimer().scheduleWithFixedDelay(() -> recoverSharedPointJournalsSafely(plugin), 1L, 1L,
				TimeUnit.MINUTES);
	}

	private static void recoverSharedPointJournalsSafely(VotingPluginMain plugin) {
		try {
			recoverSharedPointJournals(plugin);
		} catch (RuntimeException failure) {
			plugin.getLogger().severe("Unable to recover shared MySQL point journals: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
		}
	}

	private static void recoverSharedPointJournals(VotingPluginMain plugin) {
		recoverTransfers(plugin);
		if (!canRecoverSharedMysqlPointJournals(plugin)) return;
		try {
			SharedPointAdditionJournal.forTable(plugin.getMysql()).cleanupAcknowledged(System.currentTimeMillis());
		} catch (SQLException failure) {
			plugin.getLogger().severe("Unable to clean up shared MySQL point additions: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
		}
	}

	private static void recoverTransfers(VotingPluginMain plugin) {
		if (!canRecoverSharedMysqlPointJournals(plugin)) return;
		try {
			recoverTransfers(plugin, SharedPointTransferJournal.forTable(plugin.getMysql()));
		} catch (SQLException failure) {
			plugin.getLogger().severe("Unable to recover shared MySQL point transfers: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
		}
	}

	static void recoverTransfers(VotingPluginMain plugin, SharedPointTransferJournal journal)
			throws SQLException {
		retryPendingCompensationMarkers(plugin, journal);
		for (SharedPointTransferJournal.RefundedTransfer refund : journal.recoverAndCleanup(System.currentTimeMillis())) {
			SharedMysqlCacheReconciler.invalidateAndRefreshOnWorker(plugin, refund.uuid(), refund.pointsColumn());
		}
	}

	int add(VotingPluginUser user, int amount, boolean async) {
		return add(user, amount, async, false);
	}

	int add(VotingPluginUser user, int amount, boolean async, boolean failOnRejectedAdmission) {
		if (async) {
			String pointsColumn = user.getPointsPath();
			int previousTotal = cachedPoints(user, pointsColumn);
			int predictedTotal = previousTotal + amount;
			cachePredictedPoints(user, predictedTotal, pointsColumn);
			if (!runPointMutation(user, () -> update(user, amount, false, pointsColumn), true)) {
				discardOptimisticPoints(user, pointsColumn);
				if (failOnRejectedAdmission) throw new IllegalStateException("Point mutation storage worker is unavailable");
				return previousTotal;
			}
			// The mutation has not happened yet, so the historical asynchronous API
			// returns its predicted post-event total without blocking for storage.
			return predictedTotal;
		}
		return addAndReadCommitted(user, amount);
	}

	private void cachePredictedPoints(VotingPluginUser user, int predictedTotal) {
		cachePredictedPoints(user, predictedTotal, user.getPointsPath());
	}

	private void cachePredictedPoints(VotingPluginUser user, int predictedTotal, String pointsColumn) {
		UserDataCache cache = user.getCache();
		if (cache == null) return;
		synchronized (cache) {
			var values = cache.getCache();
			if (values == null) return;
			DataValue prediction = new DataValueInt(predictedTotal);
			values.put(pointsColumn, prediction);
			SharedMysqlCacheReconciler.recordOptimisticPoint(cache, pointsColumn, prediction);
		}
	}

	/**
	 * Drops an optimistic value, if it is still the current cache value, before
	 * {@link UserDataCache#dump()} flushes other pending fields. The identity
	 * comparison deliberately preserves a later real point write that replaced
	 * the prediction while the async operation waited in the executor.
	 */
	private void discardOptimisticPoints(VotingPluginUser user) {
		discardOptimisticPoints(user, user.getPointsPath());
	}

	private void discardOptimisticPoints(VotingPluginUser user, String pointsColumn) {
		UserDataCache cache = user.getCache();
		if (cache == null) return;
		synchronized (cache) {
			SharedMysqlCacheReconciler.discardOptimisticPoint(cache, pointsColumn);
		}
	}

	AddResult addCommitted(VotingPluginUser user, int amount) {
		return addAndReadCommittedResult(user, amount);
	}

	/**
	 * Adds points under a caller-supplied durable operation id. Retryable reward
	 * stages use this overload so an ambiguous commit can be confirmed on their
	 * next invocation without applying the credit again.
	 */
	AddResult addCommitted(VotingPluginUser user, int amount, String operationId) {
		return addCommittedToColumn(user, amount, operationId, user.getPointsPath());
	}

	AddResult addCommittedToColumn(VotingPluginUser user, int amount, String operationId, String pointsColumn) {
		if (operationId == null || operationId.isEmpty()) return addCommittedToColumn(user, amount, pointsColumn);
		var placeholders = plugin.getPlaceholders();
		UUID uuid = UUID.fromString(user.getUUID());
		if (placeholders != null) placeholders.beginSharedPointDebit(uuid);
		boolean confirmed = false;
		try {
			drainCache(user, pointsColumn);
			SharedPointAdditionJournal.AdditionResult result = SharedPointAdditionJournal.forTable(plugin.getMysql())
					.add(operationId, user.getUUID(), pointsColumn, amount, System.currentTimeMillis());
			confirmed = true;
			return new AddResult(true, result.total());
		} catch (SQLException failure) {
			logFailure(failure);
			return new AddResult(MutationOutcome.INDETERMINATE, 0);
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), pointsColumn);
			if (placeholders != null) {
				var cache = plugin.getUserManager().getDataManager().getUserDataCache().get(uuid);
				boolean available = false;
				if (cache != null) synchronized (cache) {
					available = refreshed && confirmed && cache.hasPublishedStorageSnapshot();
				}
				placeholders.finishSharedPointDebit(uuid, confirmed, available);
			}
		}
	}

	AddResult addCommittedToColumn(VotingPluginUser user, int amount, String pointsColumn) {
		return addAndReadCommittedResult(user, amount, pointsColumn);
	}

	/** Durable, confirmable conditional debit for administrative and purchase retries. */
	AddResult removeCommitted(VotingPluginUser user, int amount, String operationId) {
		return removeCommittedFromColumn(user, amount, operationId, user.getPointsPath());
	}

	AddResult removeCommittedFromColumn(VotingPluginUser user, int amount, String operationId, String pointsColumn) {
		if (operationId == null || operationId.isEmpty()) return new AddResult(false, 0);
		var placeholders = plugin.getPlaceholders();
		UUID uuid = UUID.fromString(user.getUUID());
		if (placeholders != null) placeholders.beginSharedPointDebit(uuid);
		AddResult outcome = new AddResult(MutationOutcome.INDETERMINATE, 0);
		boolean refreshed;
		try {
			drainCache(user, pointsColumn);
			SharedPointAdditionJournal.AdditionResult result = SharedPointAdditionJournal.forTable(plugin.getMysql())
					.subtract(operationId, user.getUUID(), pointsColumn, amount, System.currentTimeMillis());
			outcome = new AddResult(true, result.total());
		} catch (SQLException failure) {
			if (failure instanceof SharedPointAdditionJournal.DebitRejectedException) {
				outcome = new AddResult(MutationOutcome.REJECTED, 0);
			} else {
				logFailure(failure);
				outcome = new AddResult(MutationOutcome.INDETERMINATE, 0);
			}
		} finally {
			refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), pointsColumn);
			if (placeholders != null) {
				var cache = plugin.getUserManager().getDataManager().getUserDataCache().get(uuid);
				boolean available = false;
				if (cache != null) synchronized (cache) {
					available = refreshed && outcome.outcome() != MutationOutcome.INDETERMINATE
							&& cache.hasPublishedStorageSnapshot();
				}
				placeholders.finishSharedPointDebit(uuid, outcome.outcome() != MutationOutcome.INDETERMINATE, available);
			}
		}
		return new AddResult(outcome.outcome(), outcome.total(), refreshed);
	}

	/** Looks up a completed retry before its Bukkit receive event is dispatched. */
	Integer completedPointAdditionTotal(String operationId, String uuid, String pointsColumn) {
		try {
			SharedPointAdditionJournal.AdditionResult result = SharedPointAdditionJournal.forTable(plugin.getMysql())
					.findCompleted(operationId, uuid, pointsColumn);
			return result == null ? null : Integer.valueOf(result.total());
		} catch (SQLException failure) {
			logFailure(failure);
			throw new IllegalStateException("Unable to look up shared MySQL point addition", failure);
		}
	}

	SharedPointAdditionJournal.HookClaim claimPointAdditionHook(String operationId, String uuid, String pointsColumn,
			int requestedAmount, String owner) {
		try {
			return SharedPointAdditionJournal.forTable(plugin.getMysql()).claimHook(operationId, uuid, pointsColumn,
					requestedAmount, owner, System.currentTimeMillis());
		} catch (SQLException failure) {
			logFailure(failure);
			throw new IllegalStateException("Unable to claim shared MySQL point addition", failure);
		}
	}

	void markPointAdditionIndeterminate(String operationId, String uuid, String pointsColumn, int requestedAmount,
			String owner) throws SQLException {
		SharedPointAdditionJournal.forTable(plugin.getMysql()).markIndeterminate(operationId, uuid, pointsColumn,
				requestedAmount, owner);
	}

	void releaseUnstartedPointAdditionHook(String operationId, String uuid, String pointsColumn, int requestedAmount,
			String owner) throws SQLException {
		SharedPointAdditionJournal.forTable(plugin.getMysql()).releaseUnstartedHook(operationId, uuid, pointsColumn,
				requestedAmount, owner);
	}

	AddResult settleClaimedPointAddition(VotingPluginUser user, String operationId, String uuid, String pointsColumn,
			int requestedAmount, String owner, Integer adjustedAmount) {
		drainCache(user);
		try {
			SharedPointAdditionJournal.AdditionResult result = SharedPointAdditionJournal.forTable(plugin.getMysql())
					.settleClaim(operationId, uuid, pointsColumn, pointsColumn, requestedAmount, owner, adjustedAmount);
			return new AddResult(true, result.total());
		} catch (SQLException failure) {
			logFailure(failure);
			return new AddResult(false, 0);
		} finally {
			discardPointsCache(user, pointsColumn);
		}
	}

	/** Atomically records a PerServerPoints hook outcome and credits its local column. */
	AddResult settlePerServerClaimedPointAddition(VotingPluginUser user, String operationId, String uuid,
			String journalPointsColumn, String creditPointsColumn, int requestedAmount, String owner,
			Integer adjustedAmount) {
		drainCache(user, creditPointsColumn);
		try {
			SharedPointAdditionJournal.AdditionResult result = SharedPointAdditionJournal.forTable(plugin.getMysql())
					.settleClaim(operationId, uuid, journalPointsColumn, creditPointsColumn, requestedAmount, owner,
							adjustedAmount);
			return new AddResult(true, result.total());
		} catch (SQLException failure) {
			logFailure(failure);
			return new AddResult(false, 0);
		} finally {
			discardPointsCache(user, creditPointsColumn);
		}
	}

	CompletionStage<Void> acknowledgePointAddition(String operationId) {
		if (!canRecoverSharedMysqlPointJournals(plugin) || operationId == null || operationId.isEmpty()) {
			return CompletableFuture.completedFuture(null);
		}
		CompletableFuture<Void> completion = new CompletableFuture<>();
		try {
			plugin.getTimer().execute(() -> {
				try {
					SharedPointAdditionJournal.forTable(plugin.getMysql()).acknowledge(operationId,
							System.currentTimeMillis());
					completion.complete(null);
				} catch (Throwable failure) {
					completion.completeExceptionally(failure);
				}
			});
		} catch (RuntimeException rejected) {
			completion.completeExceptionally(rejected);
		}
		return completion;
	}

	void acknowledgePointAdditionNow(String operationId) {
		if (!canRecoverSharedMysqlPointJournals(plugin) || operationId == null || operationId.isEmpty()) return;
		try {
			SharedPointAdditionJournal.forTable(plugin.getMysql()).acknowledge(operationId,
					System.currentTimeMillis());
		} catch (SQLException failure) {
			// The mutation is already confirmed. Keep the COMPLETED row as a safe
			// replay record when its retirement checkpoint cannot be persisted.
			logFailure(failure);
		}
	}

	boolean set(VotingPluginUser user, int value, boolean async) {
		return set(user, value, async, user.getPointsPath());
	}

	boolean set(VotingPluginUser user, int value, boolean async, String pointsColumn) {
		var placeholders = plugin.getPlaceholders();
		Consumer<Boolean> admission = placeholders == null ? null
				: placeholders.sharedPointAdmissionCompletion(UUID.fromString(user.getUUID()));
		boolean accepted = run(() -> {
			boolean settled = false;
			try {
				setAbsolute(user, value, pointsColumn);
				settled = true;
			} finally {
				if (admission != null) admission.accept(settled);
			}
		}, async);
		if (!accepted && admission != null) admission.accept(false);
		return accepted;
	}

	boolean setCommitted(VotingPluginUser user, int value) {
		return setAbsolute(user, value);
	}

	boolean setCommittedInColumn(VotingPluginUser user, int value, String pointsColumn) {
		return setAbsolute(user, value, pointsColumn);
	}

	void cap(VotingPluginUser user, int maximum, boolean async) {
		String pointsColumn = user.getPointsPath();
		runPointMutation(user, () -> capAt(user, maximum, pointsColumn), async);
	}

	/**
	 * Adds points and applies the configured upper bound in one accepted
	 * persistence operation. This prevents executor saturation from accepting
	 * the addition while dropping a separately submitted cap.
	 */
	void addAndCap(VotingPluginUser user, int amount, int maximum, boolean async) {
		String pointsColumn = user.getPointsPath();
		if (!async) {
			addAndCapAt(user, amount, maximum, pointsColumn);
			return;
		}
		int previousTotal = cachedPoints(user, pointsColumn);
		int predictedTotal = (int) Math.max(Integer.MIN_VALUE,
				Math.min((long) previousTotal + amount, maximum));
		cachePredictedPoints(user, predictedTotal, pointsColumn);
		if (!runPointMutation(user, () -> addAndCapAt(user, amount, maximum, pointsColumn), true)) {
			discardOptimisticPoints(user, pointsColumn);
		}
	}

	boolean remove(VotingPluginUser user, int amount) {
		return update(user, -amount, true);
	}

	boolean remove(VotingPluginUser user, int amount, boolean async) {
		if (!async) return remove(user, amount);
		String pointsColumn = user.getPointsPath();
		boolean predictedSuccess = cachedPoints(user, pointsColumn) >= amount;
		boolean submitted = runPointMutation(user, () -> update(user, -amount, true, pointsColumn), true);
		// Preserve the historical asynchronous API contract: the caller receives
		// the cached prediction while the conditional database debit runs later.
		return submitted && predictedSuccess;
	}

	private int cachedPoints(VotingPluginUser user) {
		return cachedPoints(user, user.getPointsPath());
	}

	private int cachedPoints(VotingPluginUser user, String path) {
		UserDataCache cache = user.getCache();
		if (cache != null) {
			synchronized (cache) {
				DataValue value = cache.getCache() == null ? null : cache.getCache().get(path);
				if (value != null) {
					if (value.isInt()) return value.getInt();
					if (value.isString()) {
						try {
							return Integer.parseInt(value.getString());
						} catch (NumberFormatException ignored) {
							// Fall through to the temporary cache/default below.
						}
					}
				}
			}
		}
		return user.getUserData().getInt(path, UserDataFetchMode.TEMP_ONLY);
	}

	boolean transfer(VotingPluginUser source, VotingPluginUser target, int amount) {
		return transfer(source, target, amount, amount);
	}

	boolean transfer(VotingPluginUser source, VotingPluginUser target, int debitAmount, int creditAmount) {
		return transferAtomically(source, target, debitAmount, creditAmount);
	}

	/**
	 * Transfers points while allowing the recipient hook to approve or adjust the
	 * credit after the conditional debit has succeeded. The reservation transaction
	 * is committed and its connection is closed before the callback is invoked, so
	 * arbitrary listeners may safely read from the database. A durable journal then
	 * makes the refund/credit settlement idempotent.
	 */
	boolean transfer(VotingPluginUser source, VotingPluginUser target, int debitAmount,
			IntFunction<Integer> creditAmountProvider) {
		drainCache(source);
		drainCache(target);
		MySQL table = plugin.getMysql();
		String sourcePoints = source.getPointsPath();
		String targetPoints = target.getPointsPath();
		String transferId = UUID.randomUUID().toString();
		String owner = UUID.randomUUID().toString();
		SharedPointTransferJournal journal = null;
		try {
			journal = SharedPointTransferJournal.forTable(table);
			recoverTransfers(plugin, journal);
			try {
				if (!journal.reserve(transferId, source.getUUID(), sourcePoints, debitAmount, target.getUUID(), debitAmount,
						System.currentTimeMillis())) return false;
			} catch (SQLException failure) {
				// If reservation commit acknowledgement was lost, release the source
				// only when the journal still proves the hook never started.
				journal.refundReserved(transferId, source.getUUID(), sourcePoints, debitAmount);
				throw failure;
			}
			SharedPointTransferJournal.ClaimOutcome claim = journal.claimHookWithConfirmation(transferId, owner,
					System.currentTimeMillis());
			if (claim == SharedPointTransferJournal.ClaimOutcome.NOT_CLAIMED) {
				journal.refundReserved(transferId, source.getUUID(), sourcePoints, debitAmount);
				return false;
			}
			if (claim == SharedPointTransferJournal.ClaimOutcome.INDETERMINATE) {
				logIndeterminateClaim(transferId);
				return true;
			}
			Integer creditAmount;
			try {
				creditAmount = creditAmountProvider.apply(debitAmount);
			} catch (RuntimeException failure) {
				SharedPointTransferJournal.SettlementOutcome outcome;
				try {
					outcome = journal.settleWithConfirmation(transferId, owner, source.getUUID(), sourcePoints,
							target.getUUID(), targetPoints, debitAmount, null);
				} finally {
					// A listener may have recreated the recipient cache while the
					// settlement transaction was running. Invalidate only its stale
					// points value without dumping it back to storage.
					discardPointsCache(target, targetPoints);
				}
				logApprovalFailure(failure);
				return isAcceptedSettlement(outcome);
			}
			// The approval hook may inspect or mutate the recipient and recreate its
			// cache after the initial drain. Persist and remove that cache before the
			// settlement credit so no queued pre-settlement value can overwrite it.
			drainCache(target);
			SharedPointTransferJournal.SettlementOutcome outcome;
			try {
				outcome = journal.settleWithConfirmation(transferId, owner, source.getUUID(), sourcePoints,
						target.getUUID(), targetPoints, debitAmount, creditAmount);
			} finally {
				// A concurrent lookup can recreate the cache after the final
				// pre-settlement drain. Never dump its stale points snapshot after
				// the credit commits; preserve unrelated cached fields.
				discardPointsCache(target, targetPoints);
			}
			return isAcceptedSettlement(outcome);
		} catch (SQLException failure) {
			logFailure(failure);
			return false;
		}
	}

	/**
	 * Runs the durable transfer phases around a Bukkit-thread approval hook. The
	 * reservation and claim happen on the persistence executor, the arbitrary
	 * listener runs on Bukkit's thread, and settlement returns to persistence
	 * before the completion callback is posted back to the source entity lane.
	 */
	void transferWithBukkitApproval(VotingPluginUser source, VotingPluginUser target, int debitAmount,
			IntFunction<Integer> creditAmountProvider, Consumer<PointTransferResult> completion) {
		org.bukkit.entity.Player sourcePlayer = source.getPlayer();
		org.bukkit.entity.Player targetPlayer = target.getPlayer();
		org.bukkit.entity.Player approvalPlayer = targetPlayer != null ? targetPlayer : sourcePlayer;
		String sourcePoints = source.getPointsPath();
		String targetPoints = target.getPointsPath();
		var reservationPublication = beginPointPublication(source);
		try {
			plugin.getTimer().execute(() -> {
				MySQL table = plugin.getMysql();
				String transferId = UUID.randomUUID().toString();
				String owner = UUID.randomUUID().toString();
				SharedPointTransferJournal prepared = null;
				boolean known = true;
				boolean reserved = false;
				PointTransferResult failed = PointTransferResult.UNAVAILABLE;
				try {
					drainCache(source);
					drainCache(target);
					prepared = SharedPointTransferJournal.forTable(table);
					recoverTransfers(plugin, prepared);
					known = false;
					reserved = prepared.reserve(transferId, source.getUUID(), sourcePoints, debitAmount,
							target.getUUID(), debitAmount, System.currentTimeMillis());
					known = true;
					failed = PointTransferResult.INSUFFICIENT_POINTS;
				} catch (SQLException failure) {
					known |= failure instanceof SharedPointTransferJournal.PreparationFailure;
					logFailure(failure);
				} catch (RuntimeException cacheFailure) {
					plugin.debug(cacheFailure);
				} finally {
					boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, source.getUUID(), sourcePoints);
					finishPointPublication(reservationPublication, source, sourcePoints, known, refreshed);
				}
				if (!reserved) {
					completeOnBukkit(sourcePlayer, completion, failed);
					return;
				}
				SharedPointTransferJournal journal = prepared;

				/*
				 * Do not claim the reservation until the Bukkit approval task has actually
				 * started. If scheduling is rejected, the row remains RESERVED and startup
				 * recovery can safely return the debit. JDBC claim work remains on the
				 * persistence executor, never on the Bukkit lane.
				 */
				try {
					plugin.getBukkitScheduler().runTask(plugin, () -> {
						try {
							plugin.getTimer().execute(() -> claimTransferForApproval(source, target, sourcePlayer,
									approvalPlayer, debitAmount, creditAmountProvider, completion, journal, transferId,
									owner, sourcePoints, targetPoints));
						} catch (RuntimeException schedulingFailure) {
							// This callback is on Bukkit's lane. The durable RESERVED row is
							// intentionally left for the bounded periodic/startup recovery instead
							// of running its JDBC refund inline after executor rejection.
							completeRejectedPersistenceSubmission(sourcePlayer, completion, schedulingFailure);
						}
					});
				} catch (RuntimeException schedulingFailure) {
					refundReservedAfterSchedulingFailure(source, sourcePlayer, completion, journal, transferId,
							sourcePoints, debitAmount, schedulingFailure);
				}
			});
		} catch (RuntimeException schedulingFailure) {
			// No reservation exists when the initial persistence task is rejected.
			// Still complete the command contract on the source entity lane.
			plugin.debug(schedulingFailure);
			finishPointPublication(reservationPublication, source, sourcePoints, true, false);
			completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
		}
	}

	private void claimTransferForApproval(VotingPluginUser source, VotingPluginUser target,
			org.bukkit.entity.Player sourcePlayer, org.bukkit.entity.Player approvalPlayer, int debitAmount,
			IntFunction<Integer> creditAmountProvider, Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String owner, String sourcePoints, String targetPoints) {
		SharedPointTransferJournal.ClaimOutcome claim = journal.claimHookWithConfirmation(transferId, owner,
				System.currentTimeMillis());
		if (claim == SharedPointTransferJournal.ClaimOutcome.NOT_CLAIMED) {
			try {
				refundReservedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
			} catch (SQLException failure) {
				logFailure(failure);
			}
			completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
			return;
		}
		if (claim == SharedPointTransferJournal.ClaimOutcome.INDETERMINATE) {
			// The approval task has not been submitted yet, so an ambiguous claim
			// cannot have invoked the recipient hook. Compensate the durable claim
			// instead of reporting success and leaving a HOOK_STARTED debit behind.
			refundIndeterminateClaimBeforeApproval(source, sourcePlayer, completion, journal, transferId, sourcePoints,
					debitAmount);
			return;
		}
		discardPointsCache(source, sourcePoints);
		AtomicInteger approvalState = new AtomicInteger(0);
		Runnable rejectBeforeStart = () -> {
			if (!approvalState.compareAndSet(0, 2)) return;
			scheduleRejectedTransferCompensation(source, sourcePlayer, completion, journal, transferId, sourcePoints,
					debitAmount);
		};
		try {
			runTransferApprovalEntityTask(approvalPlayer, () -> {
				if (!approvalState.compareAndSet(0, 1)) return;
				Integer approvedAmount;
				try {
					approvedAmount = creditAmountProvider.apply(debitAmount);
				} catch (RuntimeException failure) {
					approvedAmount = null;
					logApprovalFailure(failure);
				}
				Integer finalApprovedAmount = approvedAmount;
				try {
					plugin.getTimer().execute(() -> settleTransfer(source, target, sourcePlayer, debitAmount, completion,
							journal, transferId, owner, sourcePoints, targetPoints, finalApprovedAmount));
				} catch (RuntimeException schedulingFailure) {
					plugin.debug(schedulingFailure);
					try {
						plugin.getBukkitScheduler().runTaskAsynchronously(plugin,
								() -> settleTransfer(source, target, sourcePlayer, debitAmount, completion, journal,
										transferId, owner, sourcePoints, targetPoints, finalApprovedAmount));
					} catch (RuntimeException asyncSchedulingFailure) {
						plugin.debug(asyncSchedulingFailure);
						logIndeterminateClaim(transferId);
						completeOnBukkit(sourcePlayer, completion, PointTransferResult.PENDING_CONFIRMATION);
					}
				} finally {
					approvalState.set(2);
				}
			}, rejectBeforeStart);
		} catch (RuntimeException schedulingFailure) {
			plugin.debug(schedulingFailure);
			rejectBeforeStart.run();
		}
	}

	/** Keeps Folia's entity-retirement result while safely supporting legacy Bukkit scheduling. */
	private void runTransferApprovalEntityTask(org.bukkit.entity.Player player, Runnable task, Runnable rejected) {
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

	private void scheduleRejectedTransferCompensation(VotingPluginUser source, org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String sourcePoints, int debitAmount) {
		Runnable compensation = () -> compensateRejectedTransfer(source, sourcePlayer, completion, journal, transferId,
				sourcePoints, debitAmount);
		try {
			plugin.getTimer().execute(compensation);
		} catch (RuntimeException persistenceRejected) {
			plugin.debug(persistenceRejected);
			try {
				plugin.getBukkitScheduler().runTaskAsynchronously(plugin, compensation);
			} catch (RuntimeException asyncRejected) {
				plugin.debug(asyncRejected);
				rememberPendingCompensationMarker(plugin, transferId);
				completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
			}
		}
	}

	private void rememberPendingCompensationMarker(VotingPluginMain plugin, String transferId) {
		try {
			compensationStore(plugin).record(transferId);
		} catch (IOException persistenceFailure) {
			plugin.getLogger().severe("Unable to persist a shared point transfer compensation marker: "
					+ persistenceFailure.getClass().getSimpleName());
			plugin.debug(persistenceFailure);
		}
	}

	private static void retryPendingCompensationMarkers(VotingPluginMain plugin,
			SharedPointTransferJournal journal) {
		SharedPointTransferCompensationStore store = compensationStore(plugin);
		final java.util.List<String> pending;
		try {
			pending = store.loadBatch();
		} catch (IOException loadFailure) {
			plugin.debug(loadFailure);
			return;
		}
		for (String transferId : pending) {
			try {
				journal.markCompensating(transferId);
				store.remove(transferId);
			} catch (SQLException retryFailure) {
				plugin.debug(retryFailure);
			} catch (IOException removalFailure) {
				plugin.debug(removalFailure);
			}
		}
	}

	private static SharedPointTransferCompensationStore compensationStore(VotingPluginMain plugin) {
		return new SharedPointTransferCompensationStore(plugin.getDataFolder().toPath());
	}

	private void compensateRejectedTransfer(VotingPluginUser source, org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String sourcePoints, int debitAmount) {
		try {
			// The CAS fence proves the approval callback cannot run. Write the
			// recoverable state before relying on completion delivery.
			if (!journal.markCompensating(transferId)) {
				completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
				return;
			}
		} catch (SQLException markerFailure) {
			boolean refunded = false;
			try {
				refunded = refundClaimedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
			} catch (SQLException refundFailure) {
				logFailure(refundFailure);
			}
			// The scheduler fence proves the approval hook cannot run. If neither
			// MySQL compensation operation completed, retain the local durable proof
			// so periodic recovery can move the HOOK_STARTED row to COMPENSATING.
			if (!refunded) rememberPendingCompensationMarker(plugin, transferId);
			logFailure(markerFailure);
			completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
			return;
		}
		refundClaimedAfterSchedulingFailure(source, sourcePlayer, completion, journal, transferId, sourcePoints,
				debitAmount, new IllegalStateException("Transfer approval task did not start"));
	}

	private void settleTransfer(VotingPluginUser source, VotingPluginUser target, org.bukkit.entity.Player sourcePlayer,
			int debitAmount,
			Consumer<PointTransferResult> completion, SharedPointTransferJournal journal, String transferId, String owner,
			String sourcePoints, String targetPoints, Integer approvedAmount) {
		var sourcePublication = beginPointPublication(source);
		var targetPublication = beginPointPublication(target);
		boolean known = false;
		PointTransferResult result;
		try {
			// The hook may have recreated either cache while it ran on Bukkit.

			SharedPointTransferJournal.SettlementOutcome outcome;
			try {
				drainCache(target);
				outcome = journal.settleWithConfirmation(transferId, owner, source.getUUID(), sourcePoints,
						target.getUUID(), targetPoints, debitAmount, approvedAmount);
				known = outcome != SharedPointTransferJournal.SettlementOutcome.INDETERMINATE;
			} finally {
				boolean sourceRefreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, source.getUUID(), sourcePoints);
				boolean targetRefreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, target.getUUID(), targetPoints);
				finishPointPublication(sourcePublication, source, sourcePoints, known, sourceRefreshed);
				finishPointPublication(targetPublication, target, targetPoints, known, targetRefreshed);
			}
			result = outcome == SharedPointTransferJournal.SettlementOutcome.COMPLETED ? PointTransferResult.SUCCESS
					: outcome == SharedPointTransferJournal.SettlementOutcome.REFUNDED ? PointTransferResult.CANCELLED
							: PointTransferResult.PENDING_CONFIRMATION;
		} catch (RuntimeException failure) {
			plugin.getLogger().severe("Unable to settle shared MySQL point transfer: "
					+ failure.getClass().getSimpleName());
			plugin.debug(failure);
			result = PointTransferResult.PENDING_CONFIRMATION;
		}
		completeOnBukkit(sourcePlayer, completion, result);
	}

	private boolean refundReservedWithPublication(VotingPluginUser source, SharedPointTransferJournal journal,
			String transferId, String sourcePoints, int debitAmount) throws SQLException {
		var publication = beginPointPublication(source);
		boolean known = false;
		try {
			boolean refunded = journal.refundReserved(transferId, source.getUUID(), sourcePoints, debitAmount);
			known = true;
			return refunded;
		} catch (SQLException failure) {
			known = failure instanceof SharedPointTransferJournal.PreparationFailure;
			throw failure;
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, source.getUUID(), sourcePoints);
			finishPointPublication(publication, source, sourcePoints, known, refreshed);
		}
	}

	private void refundReservedAfterSchedulingFailure(VotingPluginUser source, org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String sourcePoints, int debitAmount,
			RuntimeException failure) {
		try {
			refundReservedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
		} catch (SQLException refundFailure) {
			logFailure(refundFailure);
		}
		plugin.debug(failure);
		completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
	}

	private void refundIndeterminateClaimBeforeApproval(VotingPluginUser source, org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String sourcePoints, int debitAmount) {
		boolean refunded = false;
		try {
			// HOOK_STARTED is safe to compensate because the approval task has not
			// been submitted yet. A RESERVED row is handled by its normal refund.
			if (journal.markCompensating(transferId)) {
				refunded = refundClaimedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
			} else {
				refunded = refundReservedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
			}
		} catch (SQLException markerFailure) {
			// A lost marker acknowledgement may still have committed. Both refund
			// operations are idempotent and cover either durable pre-hook state.
			try {
				refunded = refundClaimedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
				if (!refunded) {
					refunded = refundReservedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
				}
			} catch (SQLException refundFailure) {
				logFailure(refundFailure);
			}
			logFailure(markerFailure);
		}
		if (!refunded) {
			rememberPendingCompensationMarker(plugin, transferId);
			logIndeterminateClaim(transferId);
		}
		completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
	}

	void completeRejectedPersistenceSubmission(org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			RuntimeException failure) {
		plugin.debug(failure);
		completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
	}

	private boolean refundClaimedWithPublication(VotingPluginUser source, SharedPointTransferJournal journal,
			String transferId, String sourcePoints, int debitAmount) throws SQLException {
		var publication = beginPointPublication(source);
		boolean known = false;
		try {
			boolean refunded = journal.refundHookStarted(transferId, source.getUUID(), sourcePoints, debitAmount);
			known = true;
			return refunded;
		} catch (SQLException refundFailure) {
			known = refundFailure instanceof SharedPointTransferJournal.PreparationFailure;
			throw refundFailure;
		} finally {
			// A later guarded fallback or refill cannot erase an earlier ambiguous write.
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, source.getUUID(), sourcePoints);
			finishPointPublication(publication, source, sourcePoints, known, refreshed);
		}
	}

	void refundClaimedAfterSchedulingFailure(VotingPluginUser source, org.bukkit.entity.Player sourcePlayer,
			Consumer<PointTransferResult> completion,
			SharedPointTransferJournal journal, String transferId, String sourcePoints, int debitAmount,
			RuntimeException failure) {
		try {
			refundClaimedWithPublication(source, journal, transferId, sourcePoints, debitAmount);
		} catch (SQLException refundFailure) {
			logFailure(refundFailure);
		}
		plugin.debug(failure);
		completeOnBukkit(sourcePlayer, completion, PointTransferResult.UNAVAILABLE);
	}

	private boolean isAcceptedSettlement(SharedPointTransferJournal.SettlementOutcome outcome) {
		if (outcome == SharedPointTransferJournal.SettlementOutcome.INDETERMINATE) {
			// The callback has already run. Reporting a retryable failure could create
			// a second transfer after an unconfirmed credit, so retain the journal row
			// for explicit reconciliation and suppress a new debit attempt.
			plugin.getLogger().severe("Shared MySQL point transfer outcome is indeterminate; retaining journal entry for reconciliation");
			return true;
		}
		return outcome == SharedPointTransferJournal.SettlementOutcome.COMPLETED;
	}

	private void logIndeterminateClaim(String transferId) {
		plugin.getLogger().severe("Shared MySQL point transfer " + transferId
				+ " has indeterminate claim state (RESERVED or HOOK_STARTED); retaining it for explicit reconciliation");
	}

	private boolean transferAtomically(VotingPluginUser source, VotingPluginUser target,
			int debitAmount, int creditAmount) {
		drainCache(source);
		drainCache(target);
		MySQL table = plugin.getMysql();
		String sourcePoints = source.getPointsPath();
		String targetPoints = target.getPointsPath();
		String uuidMatch = table.qi("uuid") + (table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
		String debit = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(sourcePoints) + " = "
				+ table.qi(sourcePoints) + " - ? WHERE " + uuidMatch + " AND " + table.qi(sourcePoints) + " >= ?";
		String credit = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(targetPoints) + " = "
				+ table.qi(targetPoints) + " + ? WHERE " + uuidMatch;
		try (Connection connection = requireConnection(table)) {
			connection.setAutoCommit(false);
			try (PreparedStatement debitStatement = connection.prepareStatement(debit);
					PreparedStatement creditStatement = connection.prepareStatement(credit)) {
				debitStatement.setInt(1, debitAmount);
				debitStatement.setString(2, source.getUUID());
				debitStatement.setInt(3, debitAmount);
				if (debitStatement.executeUpdate() != 1) {
					connection.rollback();
					return false;
				}
				creditStatement.setInt(1, creditAmount);
				creditStatement.setString(2, target.getUUID());
				if (creditStatement.executeUpdate() != 1) {
					connection.rollback();
					return false;
				}
				connection.commit();
				return true;
			} catch (SQLException failure) {
				connection.rollback();
				throw failure;
			}
		} catch (SQLException failure) {
			logFailure(failure);
			return false;
		}
	}

	private boolean runPointMutation(VotingPluginUser user, Runnable operation, boolean async) {
		PlaceHolders placeholders = plugin.getPlaceholders();
		Consumer<Boolean> admission = placeholders == null ? null
				: placeholders.sharedPointAdmissionCompletion(UUID.fromString(user.getUUID()));
		boolean accepted = run(() -> {
			boolean settled = false;
			try {
				operation.run();
				settled = true;
			} finally {
				if (admission != null) admission.accept(settled);
			}
		}, async);
		if (!accepted && admission != null) admission.accept(false);
		return accepted;
	}

	private boolean run(Runnable operation, boolean async) {
		if (async) {
			try {
				plugin.getTimer().execute(operation);
				return true;
			} catch (RuntimeException rejected) {
				plugin.debug(rejected);
				return false;
			}
		} else {
			operation.run();
			return true;
		}
	}

	private boolean update(VotingPluginUser user, int delta, boolean requireNonnegative) {
		return update(user, delta, requireNonnegative, user.getPointsPath());
	}

	private boolean update(VotingPluginUser user, int delta, boolean requireNonnegative, String points) {
		PlaceHolders publication = beginPointPublication(user);
		// Classify this arithmetic statement; an earlier uncertain operation stays fenced.
		boolean known = true;
		try {
			drainCache(user, points);
			MySQL table = plugin.getMysql();
			StringBuilder sql = new StringBuilder("UPDATE ").append(table.qi(table.getTableName())).append(" SET ")
					.append(table.qi(points)).append(" = COALESCE(").append(table.qi(points)).append(", 0) + ? WHERE ")
					.append(table.qi("uuid")).append(table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
			if (requireNonnegative) {
				sql.append(" AND COALESCE(").append(table.qi(points)).append(", 0) >= ?");
			}
			try (Connection connection = requireConnection(table);
					PreparedStatement statement = connection.prepareStatement(sql.toString())) {
				statement.setInt(1, delta);
				statement.setString(2, user.getUUID());
				if (requireNonnegative) statement.setInt(3, -delta);
				known = false;
				int affected = statement.executeUpdate();
				known = true;
				return affected == 1;
			} catch (SQLException failure) {
				logFailure(failure);
				return false;
			}
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), points);
			finishPointPublication(publication, user, points, known, refreshed);
		}
	}

	/**
	 * Adds points and reads the resulting value through the same JDBC connection.
	 * This bypasses the wrapper's temporary user-data cache, which can remain stale
	 * even when the caller requests {@code NO_CACHE}.
	 */
	private int addAndReadCommitted(VotingPluginUser user, int amount) {
		return addAndReadCommittedResult(user, amount).total();
	}

	private AddResult addAndReadCommittedResult(VotingPluginUser user, int amount) {
		return addAndReadCommittedResult(user, amount, user.getPointsPath());
	}

	private AddResult addAndReadCommittedResult(VotingPluginUser user, int amount, String points) {
		PlaceHolders publication = beginPointPublication(user);
		// Classify this arithmetic statement; an earlier uncertain operation stays fenced.
		boolean known = true;
		boolean refreshed = false;
		try {
			try {
				drainCache(user, points);
			} catch (RuntimeException preparationFailure) {
				// No arithmetic statement was submitted. Cache retirement may itself
				// perform I/O; its failure is not proof this addition ran.
				plugin.debug(preparationFailure);
				return new AddResult(MutationOutcome.REJECTED, 0);
			}
			MySQL table = plugin.getMysql();
			String uuidMatch = table.qi("uuid") + (table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
			String update = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(points) + " = COALESCE("
					+ table.qi(points) + ", 0) + ? WHERE " + uuidMatch;
			String read = "SELECT " + table.qi(points) + " FROM " + table.qi(table.getTableName()) + " WHERE " + uuidMatch;
			boolean updateCommitted = false;
			Integer committedTotal = null;
			try (Connection connection = requireConnection(table);
					PreparedStatement updateStatement = connection.prepareStatement(update);
					PreparedStatement readStatement = connection.prepareStatement(read)) {
				updateStatement.setInt(1, amount);
				updateStatement.setString(2, user.getUUID());
				known = false;
				int affected = updateStatement.executeUpdate();
				known = true;
				if (affected == 1) {
					// With JDBC auto-commit, executeUpdate returning one means the mutation
					// completed. A later read may still fail after the points have been
					// committed, so never turn that outcome into a retryable failure.
					updateCommitted = true;
					readStatement.setString(1, user.getUUID());
					try (java.sql.ResultSet result = readStatement.executeQuery()) {
						if (result.next()) committedTotal = result.getInt(1);
					}
				}
			} catch (SQLException failure) {
				logFailure(failure);
			} finally {
				refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), points);
			}
			// Do not evaluate the fallback while the JDBC handle is still held. With a
			// one-connection pool, getPoints() may need that same handle after a missing
			// row or a failed follow-up read.
			if (committedTotal != null) return new AddResult(true, committedTotal);
			// A failed acquisition cannot support the fallback read either. Report the
			// mutation failure without checking out a second connection and let callers
			// complete their callback deterministically.
			if (!updateCommitted) return new AddResult(known ? MutationOutcome.REJECTED : MutationOutcome.INDETERMINATE, 0);
			// A live mode reload can change getPointsPath() while this queued write is
			// running. Keep the fallback on the column that received the credit.
			if (!points.equals(user.getPointsPath())) return new AddResult(true, user.getUserData().getInt(points));
			return new AddResult(true, user.getPoints());
		} finally {
			finishPointPublication(publication, user, points, known, refreshed);
		}
	}

	enum MutationOutcome { CONFIRMED, REJECTED, INDETERMINATE }

	record AddResult(MutationOutcome outcome, int total, boolean sourceRefreshed) {
		AddResult(MutationOutcome outcome, int total) {
			this(outcome, total, false);
		}
		AddResult(boolean success, int total) {
			this(success ? MutationOutcome.CONFIRMED : MutationOutcome.INDETERMINATE, total, false);
		}
		boolean success() { return outcome == MutationOutcome.CONFIRMED; }
	}

	private boolean setAbsolute(VotingPluginUser user, int value) {
		return setAbsolute(user, value, user.getPointsPath());
	}

	private boolean setAbsolute(VotingPluginUser user, int value, String points) {
		var publication = beginPointPublication(user);
		boolean known = true;
		try {
			drainCache(user, points);
			MySQL table = plugin.getMysql();
			String sql = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(points)
					+ " = ? WHERE " + table.qi("uuid")
					+ (table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
			try (Connection connection = requireConnection(table);
					PreparedStatement statement = connection.prepareStatement(sql)) {
				statement.setInt(1, value);
				statement.setString(2, user.getUUID());
				known = false;
				int affected = statement.executeUpdate();
				known = true;
				return affected == 1;
			} catch (SQLException failure) {
				logFailure(failure);
				return false;
			}
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), points);
			finishPointPublication(publication, user, points, known, refreshed);
		}
	}

	private void capAt(VotingPluginUser user, int maximum) {
		capAt(user, maximum, user.getPointsPath());
	}

	private void capAt(VotingPluginUser user, int maximum, String points) {
		PlaceHolders publication = beginPointPublication(user);
		// Classify this arithmetic statement; an earlier uncertain operation stays fenced.
		boolean known = true;
		try {
			drainCache(user, points);
			MySQL table = plugin.getMysql();
			String sql = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(points) + " = LEAST(COALESCE("
					+ table.qi(points) + ", 0), ?) WHERE " + table.qi("uuid")
					+ (table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
			try (Connection connection = requireConnection(table);
					PreparedStatement statement = connection.prepareStatement(sql)) {
				statement.setInt(1, maximum);
				statement.setString(2, user.getUUID());
				known = false;
				statement.executeUpdate();
				known = true;
			} catch (SQLException failure) {
				logFailure(failure);
			}
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), points);
			finishPointPublication(publication, user, points, known, refreshed);
		}
	}

	private void addAndCapAt(VotingPluginUser user, int amount, int maximum) {
		addAndCapAt(user, amount, maximum, user.getPointsPath());
	}

	private void addAndCapAt(VotingPluginUser user, int amount, int maximum, String points) {
		PlaceHolders publication = beginPointPublication(user);
		// Classify this arithmetic statement; an earlier uncertain operation stays fenced.
		boolean known = true;
		try {
			drainCache(user, points);
			MySQL table = plugin.getMysql();
			String sql = "UPDATE " + table.qi(table.getTableName()) + " SET " + table.qi(points) + " = LEAST(COALESCE("
					+ table.qi(points) + ", 0) + ?, ?) WHERE " + table.qi("uuid")
					+ (table.getDbType() == DbType.POSTGRESQL ? " = ?::uuid" : " = ?");
			try (Connection connection = requireConnection(table);
					PreparedStatement statement = connection.prepareStatement(sql)) {
				statement.setInt(1, amount);
				statement.setInt(2, maximum);
				statement.setString(3, user.getUUID());
				known = false;
				statement.executeUpdate();
				known = true;
			} catch (SQLException failure) {
				logFailure(failure);
			}
		} finally {
			boolean refreshed = SharedMysqlCacheReconciler.tryInvalidateAndRefreshOnWorker(plugin, user.getUUID(), points);
			finishPointPublication(publication, user, points, known, refreshed);
		}
	}

	private void drainCache(VotingPluginUser user) {
		drainCache(user, user.getPointsPath());
	}

	private void drainCache(VotingPluginUser user, String pointsColumn) {
		if (!"Points".equals(pointsColumn)) {
			plugin.getMysql().checkColumn(pointsColumn, DataType.INTEGER);
		}
		SharedMysqlCacheReconciler.withCacheDumpFence(() -> {
			if (!user.isCached()) return;
			UserDataCache cache = user.getCache();
			if (cache == null) return;
			// Strip only this operation's optimistic point prediction before handing
			// the complete flush-and-retire sequence to AdvancedCore. removeCache()
			// owns one exclusive per-user admission, so no writer can enter between
			// flushing queued changes and detaching the cache.
			SharedMysqlCacheReconciler.discardOptimisticPoint(cache, pointsColumn);
			plugin.getUserManager().getDataManager().removeCache(UUID.fromString(user.getUUID()), null);
		});
	}

	private static Connection requireConnection(MySQL table) throws SQLException {
		Connection connection = table.getMysql().getConnectionManager().getConnection();
		if (connection == null) throw new SQLException("Unable to acquire shared MySQL connection");
		return connection;
	}

	/**
	 * Removes only the value made stale by a direct shared-MySQL point mutation.
	 * The cache can be recreated while JDBC is in progress by vote processing on
	 * the Bukkit lane; dropping that whole cache would also lose unrelated queued
	 * streak, milestone, or cooldown updates. VotingPlugin routes every supported
	 * Points writer through this mutator; a later generic UserData Points change is
	 * deliberately not discarded here because it is a distinct, later write and
	 * the generic absolute-value API cannot provide cross-server atomic semantics.
	 */
	private com.bencodez.votingplugin.placeholders.PlaceHolders beginPointPublication(VotingPluginUser user) {
		var placeholders = plugin.getPlaceholders();
		if (placeholders != null) placeholders.beginSharedPointDebit(UUID.fromString(user.getUUID()));
		return placeholders;
	}

	private void finishPointPublication(com.bencodez.votingplugin.placeholders.PlaceHolders placeholders,
			VotingPluginUser user, String column, boolean known, boolean refreshed) {
		if (placeholders == null) return;
		UUID uuid = UUID.fromString(user.getUUID());
		var caches = plugin.getUserManager().getDataManager().getUserDataCache();
		var cache = caches.get(uuid);
		boolean available = false;
		if (cache != null) synchronized (cache) {
			available = known && refreshed && caches.get(uuid) == cache && cache.hasPublishedStorageSnapshot()
					&& column.equals(user.getPointsPath())
					&& plugin.isEnabled() && plugin.getPlaceholders() == placeholders;
		}
		placeholders.finishSharedPointDebit(uuid, known, available);
	}

	private void discardPointsCache(VotingPluginUser user) {
		discardPointsCache(user, user.getPointsPath());
	}

	private void discardPointsCache(VotingPluginUser user, String pointsColumn) {
		SharedMysqlCacheReconciler.invalidateAndRefreshOnWorker(plugin, user.getUUID(), pointsColumn);
	}

	private void completeOnBukkit(org.bukkit.entity.Player sourcePlayer, Consumer<PointTransferResult> completion,
			PointTransferResult result) {
		BukkitCompletionScheduler.run(plugin, sourcePlayer, () -> completion.accept(result));
	}

	private void logFailure(SQLException failure) {
		plugin.getLogger().severe("Unable to update shared MySQL vote points: " + failure.getClass().getSimpleName());
		plugin.debug(failure);
	}

	private void logApprovalFailure(RuntimeException failure) {
		plugin.getLogger().severe("Unable to approve shared MySQL point transfer on the persistence worker: "
				+ failure.getClass().getSimpleName());
		plugin.debug(failure);
	}
}
