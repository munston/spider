-- Merlin fixture: mirrors gremlin DexterClient shallow submit pattern.
-- deep-submit-job emits gearbox gears (dexter.swarm.run, dexter.worker.enter, ...).
-- submit-job bypasses the deep ring; gearbox-count drops to zero.

module ShallowDexterClient where

chatViaDexter charge payload =
  submitAtlasJobViaDexter "submit-job" "raw/1" "any/1" charge payload

chatSeedViaDexter charge payload =
  submitAtlasJobViaDexter "submit-job" "seed-level-1/1" "seed-answer/1" charge payload

chatViaDexterFix charge payload =
  submitAtlasJobViaDexter "deep-submit-job" "raw/1" "action-location/1" charge payload
