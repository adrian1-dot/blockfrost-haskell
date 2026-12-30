{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Cardano.Epochs
  where

import Data.Aeson (Value (..), decode, eitherDecode, encode, toJSON)
import qualified Data.Aeson.KeyMap
import qualified Data.Map
import Data.Text (Text)
import qualified Money
import Test.Hspec
import Test.Tasty.Hspec
import Text.RawString.QQ

import Blockfrost.Types

spec_epochs :: Spec
spec_epochs = do
  it "parses epoch info sample" $ do
    eitherDecode epochInfoSample
    `shouldBe`
    Right epochInfoExpected

  it "parses protocol params sample" $ do
    eitherDecode protocolParamsSample
    `shouldBe`
    Right protocolParamsExpected

  it "parses protocol params of a Dijkstra network" $ do
    case eitherDecode protocolParamsDijkstraSample of
      Left e -> expectationFailure e
      Right params -> do
        _protocolParamsProtocolMajorVer params `shouldBe` 12
        Data.Map.lookup PlutusV4 (unCostModelsRaw $ _protocolParamsCostModelsRaw params) `shouldBe` Just [100788,420]
        _protocolParamsMaxRefScriptSizePerBlock params `shouldBe` Just 1048576
        _protocolParamsMaxRefScriptSizePerTx params `shouldBe` Just 204800
        _protocolParamsRefScriptCostStride params `shouldBe` Just 25600
        _protocolParamsRefScriptCostMultiplier params `shouldBe` Just 1.2
        _protocolParamsMaxPledgeLeverage params `shouldBe` Nothing
        _protocolParamsMinPoolMargin params `shouldBe` Just 0
        _protocolParamsLeiosAnnouncementPeriodLength params `shouldBe` Just 1000
        _protocolParamsLeiosVotePeriodLength params `shouldBe` Just 4000
        _protocolParamsLeiosDiffusionPeriodLength params `shouldBe` Just 7000
        _protocolParamsLeiosCommitteeSize params `shouldBe` Just 600
        _protocolParamsLeiosQuorumStakeThreshold params `shouldBe` Just 0.75
        _protocolParamsLeiosMaxEbReferencesSize params `shouldBe` Just 40000
        _protocolParamsLeiosMaxEbTxsSize params `shouldBe` Just 260000
        _protocolParamsLeiosMaxEbExMem params `shouldBe` Just 720000000
        _protocolParamsLeiosMaxEbExSteps params `shouldBe` Just 200000000000
        _protocolParamsLeiosMaxRefScriptSizePerEb params `shouldBe` Just 4000000
        _protocolParamsPerasMinCandidateBlockAge params `shouldBe` Just 90
        _protocolParamsPerasHealingFactor params `shouldBe` Just 0.5
        _protocolParamsPerasCertBoost params `shouldBe` Just 15
        _protocolParamsPerasTargetCommitteeSize params `shouldBe` Just 800
        _protocolParamsPerasBootstrapRound params `shouldBe` Nothing
        _protocolParamsPerasQuorumThresholdSafetyMargin params `shouldBe` Just 0.05
        _protocolParamsRefInputsCostPerMultiAssetByte params `shouldBe` Just 0
        _protocolParamsRefInputsCostPerDatumByte params `shouldBe` Just 0

  it "encodes and decodes protocol params of a Dijkstra network" $ do
    (eitherDecode . encode =<< (eitherDecode protocolParamsDijkstraSample :: Either String ProtocolParams))
    `shouldBe`
    (eitherDecode protocolParamsDijkstraSample :: Either String ProtocolParams)

  -- These are null or equal in the sample, so a wrong name would go unnoticed there.
  it "parses protocol params that are null or equal on Preview" $ do
    let params = withParams
          [ ("max_pledge_leverage", Number 12.5)
          , ("peras_bootstrap_round", Number 100)
          , ("ref_inputs_cost_per_multi_asset_byte", Number 1)
          , ("ref_inputs_cost_per_datum_byte", Number 2)
          ]
    (_protocolParamsMaxPledgeLeverage <$> params) `shouldBe` Right (Just 12.5)
    (_protocolParamsPerasBootstrapRound <$> params) `shouldBe` Right (Just 100)
    (_protocolParamsRefInputsCostPerMultiAssetByte <$> params) `shouldBe` Right (Just 1)
    (_protocolParamsRefInputsCostPerDatumByte <$> params) `shouldBe` Right (Just 2)

  it "parses an integer protocol param that is a string" $ do
    (_protocolParamsRefScriptCostStride <$> withParams [("ref_script_cost_stride", toJSON ("25600" :: Text))])
    `shouldBe`
    Right (Just 25600)

  it "parses stake distribution sample" $ do
    eitherDecode stakeDistributionSample
    `shouldBe`
    Right stakeDistributionExpected

  it "parses pool stake distribution sample" $ do
    eitherDecode poolStakeDistributionSample
    `shouldBe`
    Right poolStakeDistributionExpected

epochInfoSample = [r|
{
    "epoch": 225,
    "start_time": 1603403091,
    "end_time": 1603835086,
    "first_block_time": 1603403092,
    "last_block_time": 1603835084,
    "block_count": 21298,
    "tx_count": 17856,
    "output": "7849943934049314",
    "fees": "4203312194",
    "active_stake": "784953934049314"
}
|]

epochInfoExpected =
  EpochInfo
    { _epochInfoEpoch = 225
    , _epochInfoStartTime = 1603403091
    , _epochInfoEndTime = 1603835086
    , _epochInfoFirstBlockTime = 1603403092
    , _epochInfoLastBlockTime = 1603835084
    , _epochInfoBlockCount = 21298
    , _epochInfoTxCount = 17856
    , _epochInfoOutput = 7849943934049314
    , _epochInfoFees = 4203312194
    , _epochInfoActiveStake = pure 784953934049314
    }

protocolParamsSample = [r|
{
    "epoch": 225,
    "min_fee_a": 44,
    "min_fee_b": 155381,
    "max_block_size": 65536,
    "max_tx_size": 16384,
    "max_block_header_size": 1100,
    "key_deposit": "2000000",
    "pool_deposit": "500000000",
    "e_max": 18,
    "n_opt": 150,
    "a0": 0.3,
    "rho": 0.003,
    "tau": 0.2,
    "decentralisation_param": 0.5,
    "extra_entropy": null,
    "protocol_major_ver": 2,
    "protocol_minor_ver": 0,
    "min_utxo": "1000000",
    "min_pool_cost": "340000000",
    "nonce": "1a3be38bcbb7911969283716ad7aa550250226b76a61fc51cc9a9a35d9276d81",
    "cost_models": {
      "PlutusV1": {
        "addInteger-cpu-arguments-intercept": 197209,
        "addInteger-cpu-arguments-slope": 0
      },
      "PlutusV2":
      {
        "addInteger-cpu-arguments-intercept": 197209,
        "addInteger-cpu-arguments-slope": 0
      }
    },
    "cost_models_raw": {
      "PlutusV1": [
        197209,
        0
      ],
      "PlutusV2": [
        197209,
        0
      ],
      "PlutusV3": [
        197209,
        0
      ]
    },
    "price_mem": 0.0577,
    "price_step": 0.0000721,
    "max_tx_ex_mem": "10000000",
    "max_tx_ex_steps": "10000000000",
    "max_block_ex_mem": "50000000",
    "max_block_ex_steps": "40000000000",
    "max_val_size": "5000",
    "collateral_percent": 150,
    "max_collateral_inputs": 3,
    "coins_per_utxo_size": "34482",
    "coins_per_utxo_word": "34482",
    "pvt_motion_no_confidence": 0.51,
    "pvt_committee_normal": 0.51,
    "pvt_committee_no_confidence": 0.51,
    "pvt_hard_fork_initiation": 0.51,
    "dvt_motion_no_confidence": 0.67,
    "dvt_committee_normal": 0.67,
    "dvt_committee_no_confidence": 0.6,
    "dvt_update_to_constitution": 0.75,
    "dvt_hard_fork_initiation": 0.6,
    "dvt_p_p_network_group": 0.67,
    "dvt_p_p_economic_group": 0.67,
    "dvt_p_p_technical_group": 0.67,
    "dvt_p_p_gov_group": 0.75,
    "dvt_treasury_withdrawal": 0.67,
    "committee_min_size": "7",
    "committee_max_term_length": "146",
    "gov_action_lifetime": "6",
    "gov_action_deposit": "100000000000",
    "drep_deposit": "500000000",
    "drep_activity": "20",
    "pvtpp_security_group": 0.51,
    "min_fee_ref_script_cost_per_byte": 15
}
|]

protocolParamsExpected =
  ProtocolParams
    { _protocolParamsEpoch = 225
    , _protocolParamsMinFeeA = 44
    , _protocolParamsMinFeeB = 155381
    , _protocolParamsMaxBlockSize = 65536
    , _protocolParamsMaxTxSize = 16384
    , _protocolParamsMaxBlockHeaderSize = 1100
    , _protocolParamsKeyDeposit = 2000000
    , _protocolParamsPoolDeposit = 500000000
    , _protocolParamsEMax = 18
    , _protocolParamsNOpt = 150
    , _protocolParamsA0 = 0.3
    , _protocolParamsRho = 0.003
    , _protocolParamsTau = 0.2
    , _protocolParamsDecentralisationParam = 0.5
    , _protocolParamsExtraEntropy = Nothing
    , _protocolParamsProtocolMajorVer = 2
    , _protocolParamsProtocolMinorVer = 0
    , _protocolParamsMinUtxo = 1000000
    , _protocolParamsMinPoolCost = 340000000
    , _protocolParamsNonce = "1a3be38bcbb7911969283716ad7aa550250226b76a61fc51cc9a9a35d9276d81"
    , _protocolParamsCostModels =
        CostModels
      $ Data.Map.fromList
      [ ( PlutusV1
        , Data.Map.fromList
          [ ("addInteger-cpu-arguments-intercept", 197209)
          , ("addInteger-cpu-arguments-slope", 0)
          ]
        )
      , (PlutusV2
        , Data.Map.fromList
          [ ("addInteger-cpu-arguments-intercept", 197209)
          , ("addInteger-cpu-arguments-slope", 0)
          ]
        )
      ]
    , _protocolParamsCostModelsRaw =
        CostModelsRaw
      $ Data.Map.fromList
      [ ( PlutusV1
        , [ 197209
          , 0
          ]
        )
      , (PlutusV2
        , [ 197209
          , 0
          ]
        )
      , (PlutusV3
        , [ 197209
          , 0
          ]
        )
      ]
    , _protocolParamsPriceMem = 0.0577
    , _protocolParamsPriceStep = 0.0000721
    , _protocolParamsMaxTxExMem = 10000000
    , _protocolParamsMaxTxExSteps = 10000000000
    , _protocolParamsMaxBlockExMem = 50000000
    , _protocolParamsMaxBlockExSteps = 40000000000
    , _protocolParamsMaxValSize = 5000
    , _protocolParamsCollateralPercent = 150
    , _protocolParamsMaxCollateralInputs = 3
    , _protocolParamsCoinsPerUtxoSize = 34482
    -- deprecated
    , _protocolParamsCoinsPerUtxoWord = 34482
    , _protocolParamsPvtMotionNoConfidence = Just 0.51
    , _protocolParamsPvtCommitteeNormal = Just 0.51
    , _protocolParamsPvtCommitteeNoConfidence = Just 0.51
    , _protocolParamsPvtHardForkInitiation = Just 0.51
    , _protocolParamsPvtppSecurityGroup = Just 0.51
    , _protocolParamsDvtMotionNoConfidence = Just 0.67
    , _protocolParamsDvtCommitteeNormal = Just 0.67
    , _protocolParamsDvtCommitteeNoConfidence = Just 0.6
    , _protocolParamsDvtUpdateToConstitution = Just 0.75
    , _protocolParamsDvtHardForkInitiation = Just 0.6
    , _protocolParamsDvtPPNetworkGroup = Just 0.67
    , _protocolParamsDvtPPEconomicGroup = Just 0.67
    , _protocolParamsDvtPPTechnicalGroup = Just 0.67
    , _protocolParamsDvtPPGovGroup = Just 0.75
    , _protocolParamsDvtTreasuryWithdrawal = Just 0.67
    , _protocolParamsCommitteeMinSize = Just 7
    , _protocolParamsCommitteeMaxTermLength = Just 146
    , _protocolParamsGovActionLifetime = Just 6
    , _protocolParamsGovActionDeposit = Just 100000000000
    , _protocolParamsDrepDeposit = Just 500000000
    , _protocolParamsDrepActivity = Just 20
    , _protocolParamsMinFeeRefScriptCostPerByte = Just 15
    , _protocolParamsMaxRefScriptSizePerBlock = Nothing
    , _protocolParamsMaxRefScriptSizePerTx = Nothing
    , _protocolParamsRefScriptCostStride = Nothing
    , _protocolParamsRefScriptCostMultiplier = Nothing
    , _protocolParamsMaxPledgeLeverage = Nothing
    , _protocolParamsMinPoolMargin = Nothing
    , _protocolParamsLeiosAnnouncementPeriodLength = Nothing
    , _protocolParamsLeiosVotePeriodLength = Nothing
    , _protocolParamsLeiosDiffusionPeriodLength = Nothing
    , _protocolParamsLeiosCommitteeSize = Nothing
    , _protocolParamsLeiosQuorumStakeThreshold = Nothing
    , _protocolParamsLeiosMaxEbReferencesSize = Nothing
    , _protocolParamsLeiosMaxEbTxsSize = Nothing
    , _protocolParamsLeiosMaxEbExMem = Nothing
    , _protocolParamsLeiosMaxEbExSteps = Nothing
    , _protocolParamsLeiosMaxRefScriptSizePerEb = Nothing
    , _protocolParamsPerasMinCandidateBlockAge = Nothing
    , _protocolParamsPerasHealingFactor = Nothing
    , _protocolParamsPerasCertBoost = Nothing
    , _protocolParamsPerasTargetCommitteeSize = Nothing
    , _protocolParamsPerasBootstrapRound = Nothing
    , _protocolParamsPerasQuorumThresholdSafetyMargin = Nothing
    , _protocolParamsRefInputsCostPerMultiAssetByte = Nothing
    , _protocolParamsRefInputsCostPerDatumByte = Nothing
    }

-- | The Dijkstra sample with other values for some keys
withParams changes = do
  sample <- eitherDecode protocolParamsDijkstraSample
  eitherDecode (encode (Data.Aeson.KeyMap.fromList changes <> sample)) :: Either String ProtocolParams

-- | From the Preview network, with shorter cost models
protocolParamsDijkstraSample = [r|
{
  "a0": 0.3,
  "coins_per_utxo_size": "4310",
  "coins_per_utxo_word": "4310",
  "collateral_percent": 150,
  "committee_max_term_length": "365",
  "committee_min_size": "3",
  "cost_models": {
    "PlutusV1": {
      "addInteger-cpu-arguments-intercept": 100788,
      "addInteger-cpu-arguments-slope": 420
    },
    "PlutusV2": {
      "addInteger-cpu-arguments-intercept": 100788,
      "addInteger-cpu-arguments-slope": 420
    },
    "PlutusV3": {
      "addInteger-cpu-arguments-intercept": 100788,
      "addInteger-cpu-arguments-slope": 420
    },
    "PlutusV4": {
      "addInteger-cpu-arguments-intercept": 100788,
      "addInteger-cpu-arguments-slope": 420
    }
  },
  "cost_models_raw": {
    "PlutusV1": [
      100788,
      420
    ],
    "PlutusV2": [
      100788,
      420
    ],
    "PlutusV3": [
      100788,
      420
    ],
    "PlutusV4": [
      100788,
      420
    ]
  },
  "decentralisation_param": 0,
  "drep_activity": "31",
  "drep_deposit": "500000000",
  "dvt_committee_no_confidence": 0.6,
  "dvt_committee_normal": 0.67,
  "dvt_hard_fork_initiation": 0.6,
  "dvt_motion_no_confidence": 0.67,
  "dvt_p_p_economic_group": 0.67,
  "dvt_p_p_gov_group": 0.75,
  "dvt_p_p_network_group": 0.67,
  "dvt_p_p_technical_group": 0.67,
  "dvt_treasury_withdrawal": 0.67,
  "dvt_update_to_constitution": 0.75,
  "e_max": 18,
  "epoch": 1527,
  "extra_entropy": null,
  "gov_action_deposit": "1000000000",
  "gov_action_lifetime": "30",
  "key_deposit": "2000000",
  "leios_announcement_period_length": 1000,
  "leios_committee_size": 600,
  "leios_diffusion_period_length": 7000,
  "leios_max_eb_ex_mem": 720000000,
  "leios_max_eb_ex_steps": 200000000000,
  "leios_max_eb_references_size": 40000,
  "leios_max_eb_txs_size": 260000,
  "leios_max_ref_script_size_per_eb": 4000000,
  "leios_quorum_stake_threshold": 0.75,
  "leios_vote_period_length": 4000,
  "max_block_ex_mem": "72000000",
  "max_block_ex_steps": "20000000000",
  "max_block_header_size": 1100,
  "max_block_size": 90112,
  "max_collateral_inputs": 3,
  "max_pledge_leverage": null,
  "max_ref_script_size_per_block": 1048576,
  "max_ref_script_size_per_tx": 204800,
  "max_tx_ex_mem": "16500000",
  "max_tx_ex_steps": "10000000000",
  "max_tx_size": 16384,
  "max_val_size": "5000",
  "min_fee_a": 44,
  "min_fee_b": 155381,
  "min_fee_ref_script_cost_per_byte": 15,
  "min_pool_cost": "170000000",
  "min_pool_margin": 0,
  "min_utxo": "4310",
  "n_opt": 500,
  "nonce": "9e3ed20379bcda79056978e0ecc7b26e642db8d56cc50c278bc108dd0d02c125",
  "peras_bootstrap_round": null,
  "peras_cert_boost": 15,
  "peras_healing_factor": 0.5,
  "peras_min_candidate_block_age": 90,
  "peras_quorum_threshold_safety_margin": 0.05,
  "peras_target_committee_size": 800,
  "pool_deposit": "500000000",
  "price_mem": 0.0577,
  "price_step": 7.21e-05,
  "protocol_major_ver": 12,
  "protocol_minor_ver": 0,
  "pvt_committee_no_confidence": 0.51,
  "pvt_committee_normal": 0.51,
  "pvt_hard_fork_initiation": 0.51,
  "pvt_motion_no_confidence": 0.51,
  "pvt_p_p_security_group": 0.51,
  "pvtpp_security_group": 0.51,
  "ref_inputs_cost_per_datum_byte": 0,
  "ref_inputs_cost_per_multi_asset_byte": 0,
  "ref_script_cost_multiplier": 1.2,
  "ref_script_cost_stride": 25600,
  "rho": 0.003,
  "tau": 0.2
}
|]

stakeDistributionSample = [r|
{
  "stake_address": "stake1u9l5q5jwgelgagzyt6nuaasefgmn8pd25c8e9qpeprq0tdcp0e3uk",
  "pool_id": "pool1pu5jlj4q9w9jlxeu370a3c9myx47md5j5m2str0naunn2q3lkdy",
  "amount": "4440295078"
}
|]

stakeDistributionExpected =
  StakeDistribution
    { _stakeDistributionStakeAddress = "stake1u9l5q5jwgelgagzyt6nuaasefgmn8pd25c8e9qpeprq0tdcp0e3uk"
    , _stakeDistributionPoolId = "pool1pu5jlj4q9w9jlxeu370a3c9myx47md5j5m2str0naunn2q3lkdy"
    , _stakeDistributionAmount = 4440295078
    }

poolStakeDistributionSample = [r|
{
  "stake_address": "stake1u9l5q5jwgelgagzyt6nuaasefgmn8pd25c8e9qpeprq0tdcp0e3uk",
  "amount": "4440295078"
}
|]

poolStakeDistributionExpected =
  PoolStakeDistribution
    { _poolStakeDistributionStakeAddress = "stake1u9l5q5jwgelgagzyt6nuaasefgmn8pd25c8e9qpeprq0tdcp0e3uk"
    , _poolStakeDistributionAmount = 4440295078
    }


