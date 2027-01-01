package com.bencodez.votingplugin.tests.user;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKey;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage.TransactionScope;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.votingplugin.tests.support.ReflectiveAccess;

/** Test-only access to the non-public parts of /av MergeOfflineUUIDs. */
final class OfflineUuidMergeAccess {
	private static final String MERGE = "com.bencodez.votingplugin.user.OfflineUuidMerge";
	private static final String TRANSACTION = MERGE + "Transaction";

	private OfflineUuidMergeAccess() {
	}

	@SuppressWarnings("unchecked")
	static HashMap<String, DataValue> merge(List<? extends Map<String, DataValue>> rows) {
		return (HashMap<String, DataValue>) ReflectiveAccess.call(MERGE, null, "merge", new String[] { "List" },
				new Object[] { rows });
	}

	static int mergeInSqlite(TransactionScope scope, String tableName, List<UserDataKey> keys, String name, UUID target,
			List<UUID> uuids) {
		Object table = ReflectiveAccess.call(TRANSACTION + "$Table", null, "sqlite", new String[] { "String" },
				new Object[] { tableName });
		return (Integer) ReflectiveAccess.call(TRANSACTION, null, "merge",
				new String[] { "TransactionScope", "Table", "List", "String", "UUID", "List" },
				new Object[] { scope, table, keys, name, target, uuids });
	}
}
