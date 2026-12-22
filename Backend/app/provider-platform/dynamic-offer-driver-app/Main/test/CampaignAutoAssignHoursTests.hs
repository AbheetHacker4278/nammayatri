{-# LANGUAGE OverloadedStrings #-}

-- | A campaign's auto-assign locks (the auto-accept switch and its AutoAssignTiers tier rule) hold only inside its
-- auto-assign hours, as silent assign does; its other preference locks keep the preference hours.
module CampaignAutoAssignHoursTests (tests) where

import Data.Time (Day, TimeOfDay (..), UTCTime (..), fromGregorian, timeOfDayToTime)
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.FleetConfig as DFC
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import qualified Kernel.Types.TimeBound as TB
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import SharedLogic.DriverPreferenceLocks (DriverPreferenceLocks (..), campaignOnlyLocks)
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..))
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "campaign auto-assign hours"
    [ testGroup
        "tier lock follows the auto-assign hours"
        [ testCase "preferences all day, inside auto-assign hours: AC and tiers locked, recheck at hours end" $ do
            let locks = locksAt 9 Mg.AllDay Mg.TimeBound
            lockedPrefs locks @?= [AirConditioned, ServiceTier]
            locks.recheckAt @?= Just (atHour 10),
          testCase "preferences all day, before auto-assign hours: only AC locked, recheck when they open" $ do
            let locks = locksAt 7 Mg.AllDay Mg.TimeBound
            lockedPrefs locks @?= [AirConditioned]
            locks.recheckAt @?= Just (atHour 8),
          testCase "preferences all day, after auto-assign hours: only AC locked" $
            lockedPrefs (locksAt 12 Mg.AllDay Mg.TimeBound) @?= [AirConditioned],
          testCase "preference hours closed, auto-assign all day: only tiers locked" $
            lockedPrefs (locksAt 12 Mg.TimeBound Mg.AllDay) @?= [ServiceTier],
          testCase "both in hours (TimeBound): both locked" $
            lockedPrefs (locksAt 9 Mg.TimeBound Mg.TimeBound) @?= [AirConditioned, ServiceTier],
          testCase "both out of hours (TimeBound): nothing locked" $
            lockedPrefs (locksAt 12 Mg.TimeBound Mg.TimeBound) @?= [],
          testCase "the hidden list keeps the preference hours" $ do
            let hiddenAt h = (.policy.hidden) (campaignOnlyLocks (atHour h) (atHour h) [controls Mg.TimeBound Mg.AllDay] [lockRow {DPL.policy = PreferencePolicy {hidden = [AreaPreference], rules = campaignPolicy.rules}}])
            (hiddenAt 9, hiddenAt 12) @?= ([AreaPreference], [])
        ],
      testGroup
        "auto-accept switch lock"
        [ testCase "campaign inside auto-assign hours, toggle not allowed: locked" $
            switchLocked (MgCampaign.mgAutoAssignConfig (campaign True)) @?= True,
          testCase "campaign outside auto-assign hours: unlocked" $
            switchLocked (MgCampaign.mgAutoAssignConfig (campaign False)) @?= False
        ]
    ]

day :: Day
day = fromGregorian 2026 12 22

atHour :: Int -> UTCTime
atHour h = UTCTime day (timeOfDayToTime (TimeOfDay h 0 0))

hours :: Maybe TB.TimeBound
hours = Just (TB.BoundedByDay [(day, [(TimeOfDay 8 0 0, TimeOfDay 10 0 0)])])

campaignPolicy :: PreferencePolicy
campaignPolicy =
  PreferencePolicy
    { hidden = [],
      rules = [rule AirConditioned (ToggleValue True), rule ServiceTier AutoAssignTiers]
    }
  where
    rule p v = PreferenceRule {preference = p, mode = Locked, value = Just v, message = Nothing, showToDriver = False}

lockRow :: DPL.DriverPreferenceLock
lockRow =
  DPL.DriverPreferenceLock
    { id = Id "lock-1",
      lockerId = "cjm-1",
      lockerType = DPL.Campaign,
      merchantId = Id "m",
      merchantOperatingCityId = Id "c",
      policy = campaignPolicy,
      priority = 0,
      createdAt = atHour 0,
      updatedAt = atHour 0
    }

controls :: Mg.ControlFeatureEnableIn -> Mg.ControlFeatureEnableIn -> CampaignControls
controls preferencesIn autoAssignIn =
  CampaignControls
    { cjmId = "cjm-1",
      enabled = True,
      campaignUserLinkType = Nothing,
      controlFeatures = Nothing,
      timeBounds = hours,
      trackBehaviorMetrics = False,
      journeyType = DIJ.Daily,
      campaignStartDate = UTCTime (fromGregorian 2026 12 1) 0,
      campaignEndDate = UTCTime (fromGregorian 2027 1 1) 0,
      allowCancellationByDriver = True,
      cancelEnableIn = Mg.AllDay,
      autoAssign = Nothing,
      autoAssignEnableIn = autoAssignIn,
      poolingPriority = Nothing,
      poolingEnableIn = Mg.AllDay,
      preferencePolicy = Nothing,
      preferencePolicyEnableIn = preferencesIn,
      showAssuredLabel = False
    }

-- | City time = UTC, so local and UTC instants match.
locksAt :: Int -> Mg.ControlFeatureEnableIn -> Mg.ControlFeatureEnableIn -> DriverPreferenceLocks
locksAt h preferencesIn autoAssignIn = campaignOnlyLocks (atHour h) (atHour h) [controls preferencesIn autoAssignIn] [lockRow]

lockedPrefs :: DriverPreferenceLocks -> [DriverPreference]
lockedPrefs locks = [rule.preference | rule <- locks.policy.rules, rule.mode == Locked]

-- | The handlers' switch-lock rule over the config 'autoAssignConfigInHours' returns.
switchLocked :: Maybe DFC.AutoAssignConfig -> Bool
switchLocked = maybe False (not . (.allowDriverToToggle))

campaign :: Bool -> MgCampaign.MgPerkSource
campaign autoAssignActive =
  MgCampaign.CampaignMember
    { snapshot =
        Mg.MgCampaignSnapshot
          { journeyId = "",
            cohortJourneyMappingId = "cjm-1",
            optedIn = True,
            validTill = Nothing,
            timeBounds = hours,
            allowCancellationByDriver = True,
            cancelEnableIn = Mg.AllDay,
            autoAssign = Just (toJSON DFC.AutoAssignConfig {allowDriverToToggle = False, defaultOn = True, disableDriverAreaAndDistancePreference = False}),
            autoAssignEnableIn = Mg.TimeBound,
            poolingPriority = Nothing,
            poolingEnableIn = Mg.AllDay,
            preferencePolicy = Nothing,
            preferencePolicyEnableIn = Mg.AllDay,
            showAssuredLabel = False
          },
      perksActive = True,
      cancelPerkActive = True,
      autoAssignPerkActive = autoAssignActive,
      poolingPerkActive = True,
      preferencePolicyPerkActive = True,
      assuredLabelActive = False
    }
