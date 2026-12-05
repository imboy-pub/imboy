-module(msg_journal_projector_test_callback).
-export([project_batch/3]).
project_batch(_Consumer, _Partition, _Events) -> ok.
