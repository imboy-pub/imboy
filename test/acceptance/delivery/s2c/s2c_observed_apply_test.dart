// Run from the supplied PG30 driver. Only synthetic account IDs and fixture frames
// enter this file's JSON input. The Python driver owns the real transport ACK.
import 'dart:convert';
import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:imboy/config/const.dart';
import 'package:imboy/config/init.dart' as init;
import 'package:imboy/service/ack_manager.dart';
import 'package:imboy/service/events/events.dart';
import 'package:imboy/service/message_s2c.dart';
import 'package:imboy/service/sqlite.dart';
import 'package:imboy/service/storage.dart';
import 'package:imboy/store/model/conversation_model.dart';
import 'package:imboy/store/model/message_model.dart';
import 'package:imboy/store/repository/message_repo_sqlite.dart';
import 'package:imboy/store/repository/user_repo_local.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sqflite_common_ffi/sqflite_ffi.dart';

import '../../fixtures/sqlite_migration/migration_inventory.dart';
import '../../fixtures/sqlite_migration/sqlite_migration_fixtures.dart';

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();
  test('apply exact PG30 recipient frames before emitting wire ACKs', () async {
    final fixture = jsonDecode(
      await File(Platform.environment['S2C223_INPUT']!).readAsString(),
    ) as Map<String, dynamic>;
    final uid = fixture['uid'].toString();
    final did = fixture['did'].toString();
    final rows = List<Map<String, dynamic>>.from(fixture['observed'] as List);
    final again = List<Map<String, dynamic>>.from(
      fixture['redelivered'] as List,
    );
    final originals = Map<String, dynamic>.from(fixture['originals'] as Map);
    expect(rows, isNotEmpty);
    final supported = {
      'C2C_DEL_EVERYONE': 'C2C',
      'C2G_DEL_EVERYONE': 'C2G',
      'C2G_DEL_FOR_ME': 'C2G',
    };

    sqfliteFfiInit();
    databaseFactory = databaseFactoryFfi;
    UserRepoLocal.to.clearAuthTransitionFailureForTest();
    SharedPreferences.setMockInitialValues({Keys.currentUid: uid});
    await StorageService.init();
    await StorageService.setMap(Keys.currentUser, {
      'uid': uid,
      'nickname': 'PG30 fixture',
    });
    init.deviceId = did;
    final path = Platform.environment['S2C223_DEVICE_DB']!;
    final db = await openFixtureDatabaseAtVersion(
      version: kInventoryCurrentDbVersion,
      path: path,
    );
    SqliteService.setDbForTest(db);
    final repos = <String, MessageRepo>{};
    final sent = <String>[];
    final sub = AppEventBus.on<WebSocketMessageSendRequestEvent>().listen(
      (e) => sent.add(e.message),
    );
    final receipts = <String, String>{};
    try {
      AckManager.to;
      AppEventBus.fire(
        const WebSocketStatusChangedEvent(status: 'disconnected'),
      );
      await pumpEventQueue();
      for (final row in rows) {
        final kind = supported[row['action']]!;
        final target = row['payload']['old_msg_id'] as String;
        final original = originals[target] as Map;
        final to = original['to'].toString();
        final from = original['from'].toString();
        expect(row['from'].toString(), original['actor'].toString());
        if (row['action'] == 'C2G_DEL_FOR_ME') {
          expect(row['from'].toString(), uid);
          expect(from, isNot(uid));
        } else {
          expect(from, row['from'].toString());
        }
        expect(row['to'].toString(), uid);
        expect(original['kind'], kind);
        final peer = kind == 'C2G' || from == uid ? to : from;
        final conversation = ConversationModel(
          id: 0,
          peerId: peer,
          avatar: '',
          title: 'PG30 fixture',
          subtitle: '',
          type: kind,
          msgType: 'text',
          lastMsgId: '',
          lastTime: 1700000000000,
          unreadNum: 0,
        );
        final repo = repos.putIfAbsent(
          kind,
          () => MessageRepo(tableName: MessageRepo.getTableName(kind)),
        );
        await repo.insert(
          MessageModel(
            target,
            autoId: 0,
            type: kind,
            fromId: from,
            toId: to,
            payload: {'text': 's2c223/$target'},
            createdAt: 1700000000000,
            isAuthor: from == uid ? 1 : 0,
            conversationUk3: conversation.uk3,
            status: IMBoyMessageStatus.delivered,
            msgType: 'text',
          ),
        );
        expect(await repo.find(target), isNotNull);
      }
      for (final row in rows) {
        final target = row['payload']['old_msg_id'] as String;
        await MessageS2CService.switchS2C({
          ...row,
          'type': 'S2C',
        }, propagateErrors: true);
        await pumpEventQueue();
        expect(await repos[supported[row['action']]]!.find(target), isNull);
        expect(sent, isEmpty);
        receipts[target] = row['id'] as String;
      }
      final observer = await databaseFactory.openDatabase(
        path,
        options: OpenDatabaseOptions(readOnly: true, singleInstance: false),
      );
      try {
        for (final row in rows) {
          final target = row['payload']['old_msg_id'] as String;
          final repo = repos[supported[row['action']]]!;
          expect(
            await observer.query(
              repo.tableName,
              columns: [MessageRepo.id],
              where: '${MessageRepo.id} = ?',
              whereArgs: [target],
            ),
            isEmpty,
          );
        }
      } finally {
        await observer.close();
      }
      AppEventBus.fire(const WebSocketStatusChangedEvent(status: 'connected'));
      await pumpEventQueue();
      for (final repeated in again) {
        final target = repeated['payload']['old_msg_id'] as String;
        expect(receipts[target], repeated['id']);
        await MessageS2CService.switchS2C({
          ...repeated,
          'type': 'S2C',
        }, propagateErrors: true);
        await pumpEventQueue();
        expect(
          await repos[supported[repeated['action']]]!.find(target),
          isNull,
        );
      }
      expect(
        sent,
        unorderedEquals(receipts.values.map((id) => 'CLIENT_ACK,S2C,$id,$did')),
      );
      await File(Platform.environment['S2C223_RESULT']!).writeAsString(
        jsonEncode({
          'nonce': fixture['nonce'],
          'role': fixture['role'],
          'applied': receipts,
        }),
        flush: true,
      );
    } finally {
      await sub.cancel();
      AckManager.to.dispose();
      for (final repo in repos.values) {
        await repo.waitForFtsReindexForTest();
      }
      SqliteService.setDbForTest(null);
      await db.close();
    }
  });
}
