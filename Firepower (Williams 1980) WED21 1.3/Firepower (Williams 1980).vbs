
'############################################################################################
'#######                                                                             ########
'#######                       FirePower   (Drop Target Mod)                          ########
'#######                            (Williams 1980)                                  ########
'#######                                                                             ########
'############################################################################################
' Version 1.1 DarthMarino, Based on WED21's table
'
' Thanks To:
' GTXJoe for the Primative Collection
' Walamab for script help from his FirePower
' UncleReamus and Noah Fentz for some images from their VP9 FirePower
' Hauntfreaks for help in the planet redraw!
' Flupper for the physics starting point
' Every other author for their amazing work!

Option Explicit
Randomize


'----- FlexDMD Options -----
Dim UseFlexDMD:UseFlexDMD = 1   	' 0 = off, 1 = on. Replaces external dmd if enabled . For 7 digit rom.
Const FlexScoreColour = 0			' 0 = yellow (default), 1 = cyan, 2 = red, 3 = Green, 4 = blue, 5 = white
Const FlexScoreFont = 0				' 0 = default, 1 = alternative
Const FlexOtherTextColour = 0		' 0 = red (default), 1 = cyan, 2 = yellow, 3 = Green, 4 = blue, 5 = white



On Error Resume Next
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "You need the controller.vbs in order to run this table, available in the vp10 package"
On Error Goto 0

Const cGameName="frpwr_b7",UseSolenoids=25,UseLamps=1,UseGI=0,SSolenoidOn="SolOn",SSolenoidOff="SolOff", SCoin="coin"

Const BallSize = 52
'Const Ballmass = 2
if table1.showdt = false then railleft.visible = 0:railright.visible = 0

LoadVPM "01560000", "S6.VBS", 3.26

Dim T1Step,T2Step,T3Step,T4Step,T5Step,T6Step,topPWRStep,midPWRStep,BtmPWRStep,CTStep,DTMod,CenterPost
Dim trTrough



'-----------------------------------------------
'***********************************************
'-----------------------------------------------
'
' T O G G L E   D R O P   T A R G E T   M O D   O P T I O N
'-----------------------------------------------------------
' 
'To play with the drop target mod, set the below line to DTMod=1
'To play with the production targets, set the below line to DTMod=0
'-----------------------------------------------
'***********************************************
'-----------------------------------------------

DTMod=0



'---------------------------------------------------'-----------------------------------------------
'***********************************************
'-----------------------------------------------
'
' T O G G L E   C E N T E R   P O S T   M O D   O P T I O N
'-----------------------------------------------------------
' 
'To play with the center post mod, set the below line to centerpost=1
'To play without the post, set the below line to centerpost=0
'-----------------------------------------------
'***********************************************
'-----------------------------------------------

CenterPost=0



' Set up consts with easy names for solenoid numbers
Const cBallRelease = 1
Const cLeftEjectHole = 4
Const cRightEjectHole = 5
Const cUpperEjectHole = 6
Const cBallSaveKick = 7
Const cBallRampThrower = 8
Const cCreditKnocker = 14
Const cFlashLamps = 15
Const cTopLeftBumper = 17
Const cBottomLeftBumper = 18
Const cTopRightBumper = 19
Const cBottomRightBumper = 20
Const cRightSlingShot = 21
Const cLeftSlingShot = 22
'---------------------------------------------------

'---------------------------------------------------
' Setup Consts with easy names for switch numbers
Const cOutHoleSW = 9
Const cLeftOutsideRolloverSW = 10
Const cLeftInsideRolloverSW = 11
Const cLeftKickerSW = 12
Const cLeftEjectHoleSW = 13
Const cUpperMiddleLeftStandupSW = 14
Const cSpinnerSW = 15
Const cTopLeftStandupSW = 16
Const cTarget1SW = 17
Const cTarget2SW = 18
Const cTarget3SW = 19
Const cTarget4SW = 21
Const cTarget5SW = 22
Const cTarget6SW = 23
Const cBottomLeftBumperSW = 25
Const cTopLeftBumperSW = 26
Const cTopRightBumperSW = 27
Const cBottomRightBumperSW = 28
Const cTopCenterTargetSW = 29
Const cRightEjectHoleSW = 30
Const cUpperTopRightStandupSW = 31
Const cFRolloverSW = 32
Const cIRolloverSW = 33
Const cRRolloverSW = 34
Const cERolloverSW = 35
Const cUpperRightEjectHoleSW = 36
Const cLowerTopRightStnadupSW = 37
Const cMIddleRightStandupSW = 38
Const cTopPOWERTargetSW = 39
Const cMiddlePOWERTargetSW = 40
Const cBottomPOWERTargetSW = 41
Const cRightKickerSW = 42
Const cRightInsideRolloverSW = 43
Const cRightOutsideRolloverSW = 44
Const cRightFlipperSW = 45
Const cBallShooterSW = 46
Const cPlayfieldTiltSW = 47
Const cLowerRightStandupSW = 48
Const cCenterMiddleLeftStandupSW = 49
Const cLowerMiddleLeftStuandupSW = 50
Const cLeftBallRampSW = 51  
Const cLeftEjectRolloverSW = 53
Const cRightEjectRolloverSW = 54
Const cRightBallRampSW = 57 
Const cCenterBallRampSW = 58 
'--------------------------------------------------

'Solenoids Setup
SolCallback(cBallRelease) = "trTrough.SolIn"
SolCallback(cLeftEjectHole) = "LeftEjectHole"
SolCallback(cRightEjectHole) = "RightEjectHole"
SolCallback(cUpperEjectHole) = "UpperEjectHole"
SolCallback(cBallSaveKick) = "BallSaveKick"
SolCallback(cBallRampThrower) = "trTrough.SolOut"
SolCallback(cFlashLamps) = "Flashers"
SolCallback(cCreditKnocker) = "CreditKnocker"
SolCallback(cRightSlingShot) = "sRightSlingShot"
SolCallback(cLeftSlingShot) = "sLeftSlingShot"
SolCallback(sLRFlipper) = "SolRFlipper"
SolCallback(sLLFlipper) = "SolLFlipper"
If dtmod=1 then
     SolCallback(2) = "LBankReset"
     SolCallback(3) = "RBankReset"
End If

'------------------------------------------------------------------
' Setup Solenoid Subs
Sub LeftEjectHole(enabled)
	if enabled Then
		KLeftEjectHole.Kick 180, 10
		controller.Switch(cLeftEjectHoleSW)=0
		Playsound "Popper_ball",0, 1*3, 0.1, 1
	end If
End Sub

Sub RightEjectHole(enabled)
	if enabled Then
		KRightEjectHole.Kick 180,10
		Controller.Switch(cRightEjectHoleSW)=0
		Playsound "Popper_ball",0, 1*3, 0.1, 0.0
	end If
End Sub

Sub UpperEjectHole(enabled)
	if enabled Then
		KUpperEjectHole.Kick -90,10
		Controller.Switch(cUpperRightEjectHoleSW)=0
	Playsound "Popper_ball",0, 1*3, 0.1, 0.5
	end if
End Sub

Sub CreditKnocker(enabled)
	if enabled then
	Playsound "knocker",0, 1, 0.1, 0.5
	'DOF 14,2
	end if
end Sub


'**********Sling Shot Animations
' Rstep and Lstep  are the variables that increment the animation
'****************
Dim RStep, Lstep

Sub RightSlingShot_Slingshot()
	vpmTimer.PulseSW cRightKickerSW
End Sub

Sub LeftSlingShot_Slingshot()
	vpmTimer.PulseSW cLeftKickerSW
End Sub

Sub sRightSlingShot(enabled)
	If enabled Then
    PlaySound "slingshotRight", 0, 1, 0.05, 0.05
    RSling.Visible = 0
    RSling1.Visible = 1
    sling1.TransZ = -20
    RStep = 0
    RightSlingShot.TimerEnabled = 1
	End If
End Sub

Sub RightSlingShot_Timer
    Select Case RStep
        Case 3:RSLing1.Visible = 0:RSLing2.Visible = 1:sling1.TransZ = -10
        Case 4:RSLing2.Visible = 0:RSLing.Visible = 1:sling1.TransZ = 0:RightSlingShot.TimerEnabled = 0
    End Select
    RStep = RStep + 1
End Sub

Sub sLeftSlingShot(enabled)
	If enabled Then
    PlaySound "slingshotLeft",0,1,-0.05,0.05
    LSling.Visible = 0
    LSling1.Visible = 1
    sling2.TransZ = -20
    LStep = 0
    LeftSlingShot.TimerEnabled = 1
	End If
End Sub

Sub LeftSlingShot_Timer
    Select Case LStep
        Case 3:LSLing1.Visible = 0:LSLing2.Visible = 1:sling2.TransZ = -10
        Case 4:LSLing2.Visible = 0:LSLing.Visible = 1:sling2.TransZ = 0:LeftSlingShot.TimerEnabled = 0
    End Select
    LStep = LStep + 1
End Sub

'Drop Targets
dim dtLbank, dtRbank

         set dtLBank = new cvpmdroptarget
         With dtLBank
             .InitDrop Array(DTarget1, DTarget2, DTarget3,AltDT1,AltDT2,AltDT3), Array(17, 18, 19,99,99,99)
             .Initsnd "droptargetL", "resetdropL"
             .CreateEvents "dtLBank"
         End With
 
         set dtRBank = new cvpmdroptarget
         With dtRBank
             .InitDrop Array(DTarget4, DTarget5, DTarget6,AltDT4,AltDT5,AltDT6), Array(21, 22, 23,99,99,99)
             .Initsnd "droptargetR", "resetdropR"
             .CreateEvents "dtRBank"
         End With

Sub LBankReset(enabled)

 		If enabled Then
 			dtLBank.SolDropUp enabled
 			dtLBank.SolDropUp enabled
 			dtLBank.SolDropUp enabled
 			dtLBank.SolDropUp enabled
 			dtLBank.SolDropUp enabled
 		End If
 	End Sub
 
 	Sub RBankReset(enabled)

 		If enabled Then
 			dtRBank.SolDropUp enabled
 			dtRBank.SolDropUp enabled
 			dtRBank.SolDropUp enabled
 			dtRBank.SolDropUp enabled
 			dtRBank.SolDropUp enabled
 		End If
 End Sub




'Drop Target Reset Safeguards
Sub LTcheck_Timer()
If DTarget1.isdropped=1 and DTarget2.isdropped=1 and DTarget3.isdropped=1  then 
LProtect.isdropped=0
RProtect.isdropped=0
Protect.enabled=True
LTReset.Enabled=True
LTCheck.enabled=False
End If
End Sub
Sub RTcheck_Timer()
If DTarget4.isdropped=1 and DTarget5.isdropped=1 and DTarget6.isdropped=1 then 
LProtect.isdropped=0
RProtect.isdropped=0
Protect.enabled=True
RTReset.Enabled=True
RTCheck.enabled=False
End If
End Sub

Sub LTReset_Timer()
If DTarget1.isdropped=1 and DTarget2.isdropped=1 and DTarget3.isdropped=1  then 
Dtarget1.isdropped=0
DTarget2.isdropped=0 
DTarget3.isdropped=0
playsound "resetdropL"
End If
LTCheck.Enabled=True
LTReset.Enabled=False
End Sub

Sub RTReset_Timer()
If DTarget4.isdropped=1 and DTarget5.isdropped=1 and DTarget6.isdropped=1 then 
DTarget4.isdropped=0
DTarget5.isdropped=0 
DTarget6.isdropped=0
playsound "resetdropR"
End If
RTCheck.Enabled=True
RTReset.Enabled=False
End Sub

Sub AltCheckL_Timer()
If AltDT1.isdropped=0 then DTarget1.isdropped=0
If AltDT2.isdropped=0 then DTarget2.isdropped=0
If AltDT3.isdropped=0 then DTarget3.isdropped=0
 If AltDT1.isdropped=1 and AltDT2.isdropped=1 and AltDT3.isdropped=1  then 
  AltDT1.IsDropped=0
  AltDT2.IsDropped=0
  AltDT3.IsDropped=0 
 End If
End Sub
Sub AltCheckR_Timer()
If AltDT4.isdropped=0 then DTarget4.isdropped=0
If AltDT5.isdropped=0 then DTarget5.isdropped=0
If AltDT6.isdropped=0 then DTarget6.isdropped=0
 If AltDT4.isdropped=1 and AltDT5.isdropped=1 and AltDT6.isdropped=1  then  
  AltDT4.IsDropped=0
  AltDT5.IsDropped=0
  AltDT6.IsDropped=0
 End If
End Sub

Sub Protect_Timer()
LProtect.isdropped=1
RProtect.isdropped=1
Protect.enabled=False
End Sub

dim MBon
MBon=0
Sub Multisafe1_Timer()
 If MBon>1 Then
 Multisafe2.Enabled=True
 End If
End Sub

Sub Multisafe2_Timer()
 If MBon>1 Then
  If DTarget1.isdropped=1 then DTarget1.isdropped=0
  If DTarget2.isdropped=1 then DTarget2.isdropped=0
  If DTarget3.isdropped=1 then DTarget3.isdropped=0
  If DTarget4.isdropped=1 then DTarget4.isdropped=0
  If DTarget5.isdropped=1 then DTarget5.isdropped=0
  If DTarget6.isdropped=1 then DTarget6.isdropped=0
End If
Multisafe2.Enabled=False
End Sub

Sub Drain2_Hit()
drain2.kick 180,10
MBon=MBon-1
End Sub
Sub Trigger1_hit
MBon=MBon+1
End Sub




'-----------------------------------------------------------------------
' Flipper Solenoid Handlers

sub SolRFlipper(enabled)
	if enabled Then
		PlaySound "Fx_FlipperUp", 0, 1, 0.05, 0.05
		RightFlipper.RotateToEnd

	Else
		PlaySound "Fx_FlipperDown", 0, 1, 0.05, 0.05
		RightFlipper.RotateToStart	
	end If
end Sub


sub SolLFlipper(enabled)
	if enabled Then
		PlaySound "Fx_FlipperUp", 0, 1, -0.05, 0.05
		LeftFlipper.RotateToEnd
	Else
		PlaySound "Fx_FlipperDown", 0, 1, -0.05, 0.05
		LeftFlipper.RotateToStart
	end If
end Sub
'-----------------------------------------------------------------------
' Handle eject hole hit and unhit events and set corresponding switches
Sub KLeftEjectHole_Hit()
	controller.Switch(cLeftEjectHoleSW)=1
MBon=MBon-1
Playsound "fx_kicker_enter"
End Sub

Sub KLeftEjectHole_UnHit()
	controller.Switch(cLeftEjectHoleSW)=0
MBon=MBon+1
End Sub

Sub KRightEjectHole_Hit()
MBon=MBon-1
	controller.Switch(cRightEjectHoleSW)=1
Playsound "fx_kicker_enter"
End Sub

Sub KRightEjectHole_UnHit()
	controller.Switch(cRightEjectHoleSW)=0
MBon=MBon+1
End Sub

Sub KUpperEjectHole_Hit()
MBon=MBon-1
	controller.Switch(cUpperRightEjectHoleSW)=1
Playsound "fx_kicker_enter"
End Sub

Sub KUpperEjectHole_Unhit()
	controller.Switch(cUpperRightEjectHoleSW)=0
MBon=MBon+1
End Sub

Sub BallSaveKick(enabled)
	if enabled Then
		Playsound "slingshotleft", 0, .67, -0.05, 0.05
	End If

End Sub



Sub Flashers(enabled)
	If enabled Then
		LFire1.State = LightStateOn
		LFire2.State = LightStateOn
		LPower1.State = LightStateOn
		LPower2.State = LightStateOn
LFireFlash.State = LightStateOn
LPowerFlash.State = LightStateOn
	Else	
		LFire1.State = LightStateOff
		LFire2.State = LightStateOff
		LPower1.State = LightStateOff
		LPower2.State = LightStateOff
LFireFlash.State = LightStateOff
LPowerFlash.State = LightStateOff
	End If
End Sub

'---------------------------------------------------------------------------------
'Initialize Table

Sub Table1_Init()

	' initalise the FlexDMD display
    If UseFlexDMD Then FlexDMD_Init

	vpmInit Me
	With Controller      
 		  .GameName = cGameName
          If Err Then MsgBox "Can't start Game " & cGameName & vbNewLine & Err.Description:Exit Sub
          .SplashInfoLine = "Firepower Williams 1980" & vbNewLine & "Created for VPX by WED21"
          .HandleKeyboard = 0
          .ShowTitle = 0
          .ShowFrame = 0
          .HandleMechanics = 0
		  .ShowDMDOnly = 1
		  .Hidden = UseFlexDMD
 		 .dip(0)=&h02  'Set to usa
		  If UseFlexDMD Then ExternalEnabled = .Games(cGameName).Settings.Value("showpindmd")
		  If UseFlexDMD Then .Games(cGameName).Settings.Value("showpindmd") = 0
          On Error Resume Next
         ' .Run GetPlayerHWnd
          If Err Then MsgBox Err.Description
          On Error Goto 0
      End With
		Controller.Run	
PinMameTimer.enabled = 1
vpmMapLights AllLights

vpmNudge.TiltSwitch=cPlayfieldTiltSW
    vpmNudge.Sensitivity=1
'----------------------------------------------
'Setup Ball Trough Object
Set trTrough = new cvpmTrough
trTrough.CreateEvents "trTrough", Array(Drain, BallRelease)
trTrough.balls = 3
trTrough.size = 3
trTrough.EntrySw = cOutHoleSW
trTrough.InitEntrySounds "DrainShort", "DrainShort", "DrainShort"
trTrough.InitExitSounds "BallRelease", "BallRelease"
trTrough.addsw 2,cLeftBallRampSW
trTrough.addsw 1, cCenterBallRampSW
trTrough.addsw 0, cRightBallRampSW
trTrough.initexit BallRelease, 90, 10
trTrough.StackExitBalls = 1
trTrough.MaxBallsPerKick = 1
trTrough.Reset

'----------------------------------------------

Dim DesktopMode: DesktopMode = Table1.ShowDT

If DesktopMode = True Then 'Show Desktop components
	RailLeft.visible=1
	RailRight.visible=1
	DisplayTimer7.enabled = True
	P1D1.visible = 1
	P1D2.visible = 1
	P1D3.visible = 1
	P1D4.visible = 1
	P1D5.visible = 1
	P1D6.visible = 1
	P1D7.visible = 1
	P2D1.visible = 1
	P2D2.visible = 1
	P2D3.visible = 1
	P2D4.visible = 1
	P2D5.visible = 1
	P2D6.visible = 1
	P2D7.visible = 1
	P3D1.visible = 1
	P3D2.visible = 1
	P3D3.visible = 1
	P3D4.visible = 1
	P3D5.visible = 1
	P3D6.visible = 1
	P3D7.visible = 1
	P4D1.visible = 1
	P4D2.visible = 1
	P4D3.visible = 1
	P4D4.visible = 1
	P4D5.visible = 1
	P4D6.visible = 1
	P4D7.visible = 1
	BaD1.visible = 1
	BaD2.visible = 1
	CrD1.visible = 1
	CrD2.visible = 1
	
Else
	RailLeft.visible=0
	RailRight.visible=0
	'DisplayTimer7.enabled = False
	P1D1.visible = 0
	P1D2.visible = 0
	P1D3.visible = 0
	P1D4.visible = 0
	P1D5.visible = 0
	P1D6.visible = 0
	P1D7.visible = 0
	P2D1.visible = 0
	P2D2.visible = 0
	P2D3.visible = 0
	P2D4.visible = 0
	P2D5.visible = 0
	P2D6.visible = 0
	P2D7.visible = 0
	P3D1.visible = 0
	P3D2.visible = 0
	P3D3.visible = 0
	P3D4.visible = 0
	P3D5.visible = 0
	P3D6.visible = 0
	P3D7.visible = 0
	P4D1.visible = 0
	P4D2.visible = 0
	P4D3.visible = 0
	P4D4.visible = 0
	P4D5.visible = 0
	P4D6.visible = 0
	P4D7.visible = 0
	BaD1.visible = 0
	BaD2.visible = 0
	CrD1.visible = 0
	CrD2.visible = 0
	BGR1up.visible=0
	BGR2up.visible=0
	BGR3up.visible=0
	BGR4up.visible=0
	BGR1cp.visible=0
	BGR2cp.visible=0
	BGR3cp.visible=0
	BGR4cp.visible=0
	BGRtilt.visible=0
	BGRgo.visible=0
	BGRsa.visible=0
	BGRmatch.visible=0
	BGRbip.visible=0
	BGRhs.visible=0
end If

end Sub

Sub TargetSetup_timer()

If DTMod= 0 Then
DTarget1.visible=0
DTarget1.collidable=0
DTarget2.visible=0
DTarget2.collidable=0
DTarget3.visible=0
DTarget3.collidable=0
DTarget4.visible=0
DTarget4.collidable=0
DTarget5.visible=0
DTarget5.collidable=0
DTarget6.visible=0
DTarget6.collidable=0
DTarget7.visible=0
DTarget8.visible=0
DTarget9.visible=0
DTarget10.visible=0
DTarget11.visible=0
DTarget12.visible=0
Else
Target1.visible=0
Target1.collidable=0
Target2.visible=0
Target2.collidable=0
Target3.visible=0
Target3.collidable=0
Target4.visible=0
Target4.collidable=0
Target5.visible=0
Target5.collidable=0
Target6.visible=0
Target6.collidable=0
LTCheck.enabled=True
RTCheck.enabled=True
AltCheckL.enabled=True
AltCheckR.enabled=True
Multisafe1.Enabled=True
TopPOWERTarget.image="FirePowerTarget"
MiddlePOWERTarget.image="FirePowerTarget"
BottomPOWERTarget.image="FirePowerTarget"
End If
If CenterPost=0 Then
metalbase7.isdropped=1
metalbase7.collidable=0
pin1.collidable=0
pin1.visible=0
PegMetalT1.z=-100
Else
Primitive13.z=-50
Primitive13.collidable=0
Primitive14.z=-50
Primitive14.collidable=0
End If
TargetSetup.Enabled=0
End Sub


Sub Table1_Exit()
	Controller.Pause = False
	Controller.Stop
	If UseFlexDMD then
		If IsObject(FlexDMD) Then 
			If Not FlexDMD is Nothing Then
				FlexDMD.Show = False
				FlexDMD.Run = False
				FlexDMD = NULL
			End If
		End if
		Controller.Games(cGameName).Settings.Value("showpindmd") = ExternalEnabled
	End if
End Sub

'-----------------------------------------------------------------
' Setup Switch Subs

Sub LeftOutsideRollover_hit()
	vpmtimer.pulsesw cLeftOutsideRolloverSW
	if LShieldOn.state = lightstateon Then
		KBallSaveKicker.enabled = 1
	Else
		KballsaveKicker.enabled = 0	
	end if
End Sub


Sub LeftInsideRollover_hit:vpmtimer.pulsesw cLeftInsideRolloverSW:End Sub
Sub LeftInsideRollover_unhit:Controller.Switch(cLeftInsideRolloverSW)=0:End Sub



Sub UpperMiddleLeftStandup_hit:vpmtimer.pulsesw cUpperMiddleLeftStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub UpperMiddleLeftStandup_unhit:Controller.Switch(cUpperMiddleLeftStandupSW)=0:End Sub

Sub Spinner_Spin:vpmTimer.PulseSw cSpinnerSW:End Sub

Sub TopLeftStandup_hit:vpmtimer.pulsesw cTopLeftStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub TopLeftStandup_unhit:Controller.Switch(cTopLeftStandupSW)=0:End Sub


'----------------
'TargetSubs
Sub Target1_hit()
	vpmTimer.PulseSw cTarget1SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub Target2_hit()
	vpmTimer.PulseSw cTarget2SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub

Sub Target3_hit()
	vpmTimer.PulseSw cTarget3SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub Target4_hit()
	vpmTimer.PulseSw cTarget4SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub Target5_hit()
	vpmTimer.PulseSw cTarget5SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub

Sub Target6_hit()
	vpmTimer.PulseSw cTarget6SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub DTarget1_hit()
AltDT1.isdropped=1
	vpmTimer.PulseSw cTarget1SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub DTarget2_hit()
AltDT2.isdropped=1
	vpmTimer.PulseSw cTarget2SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub

Sub DTarget3_hit()
AltDT3.isdropped=1
	vpmTimer.PulseSw cTarget3SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub DTarget4_hit()
AltDT4.isdropped=1
	vpmTimer.PulseSw cTarget4SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub DTarget5_hit()
AltDT5.isdropped=1
	vpmTimer.PulseSw cTarget5SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub

Sub DTarget6_hit()
AltDT6.isdropped=1
	vpmTimer.PulseSw cTarget6SW
	Playsound "Target", 0, 1, 0.1, 0.05
End Sub


Sub TopPowerTarget_hit()
	vpmTimer.PulseSw cTopPOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
End Sub


Sub MIddlePOWERTarget_hit()
	vpmTimer.PulseSw cMiddlePOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
End Sub


Sub BottomPOWERTarget_hit()
	vpmTimer.PulseSw cBottomPOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
End Sub


Sub TopCenterTarget_hit()
	vpmTimer.PulseSw  cTopCenterTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
End Sub

Sub Bumper4_hit:vpmTimer.PulseSw cBottomLeftBumperSW:Playsound "Fx_Bumper1",0, 1, 0.05, 0.05:End Sub

Sub Bumper1_hit:vpmTimer.PulseSw cTopLeftBumperSW:Playsound "Fx_Bumper2",0, 1, 0.05, 0.05:End Sub

Sub Bumper2_hit:vpmTimer.PulseSw cTopRightBumperSW:Playsound "Fx_Bumper3",0, 1, 0.05, 0.05:End Sub

Sub Bumper3_hit:vpmTimer.PulseSw cBottomRightBumperSW:Playsound "Fx_Bumper4",0, 1, 0.05, 0.05:End Sub




Sub FRollover_hit:vpmtimer.pulsesw cFRolloverSW:End Sub
Sub FRollover_unhit:Controller.Switch(cFRolloverSW)=0:End Sub

Sub IRollover_hit:vpmtimer.pulsesw cIRolloverSW:End Sub
Sub IRollover_unhit:Controller.Switch(cIRolloverSW)=0:End Sub

Sub RRollover_hit:vpmtimer.pulsesw cRRolloverSW:End Sub
Sub RRollover_unhit:Controller.Switch(cRRolloverSW)=0:End Sub

Sub ERollover_hit:vpmtimer.pulsesw cERolloverSW:End Sub
Sub ERollover_unhit:Controller.Switch(cERolloverSW)=0:End Sub


Sub LowerTopRightStandup_hit:vpmtimer.pulsesw cLowerTopRightStnadupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub LowerTopRightStandup_unhit:Controller.Switch(cLowerTopRightStnadupSW)=0:End Sub

Sub MiddleRightStandup_hit:vpmtimer.pulsesw cMIddleRightStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub MiddleRightStandup_unhit:Controller.Switch(cMIddleRightStandupSW)=0:End Sub


Sub RightInsideRollover_hit:vpmtimer.pulsesw cRightInsideRolloverSw:End Sub
Sub RightInsideRollover_unhit:Controller.Switch(cRightInsideRolloverSW)=0:End Sub

Sub RightOutsideRollover_hit:vpmtimer.pulsesw cRightOutsideRolloverSW:End Sub
Sub RightOutsideRollover_unhit:Controller.Switch(cRightOutsideRolloverSW)=0:End Sub

Sub BallShooter_hit:Controller.Switch(cBallShooterSW)=1:End Sub
Sub BallShooter_unhit:Controller.Switch(cBallShooterSW)=0:End Sub

Sub LowerRightStandup_hit:vpmtimer.pulsesw cLowerRightStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub LowerRightStandup_unhit:Controller.Switch(cLowerRightStandupSW)=0:End Sub


Sub CenterMIddleLeftStandup_hit:vpmtimer.pulsesw cCenterMiddleLeftStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub CenterMIddleLeftStandup_unhit:Controller.Switch(cCenterMiddleLeftStandupSW)=0:End Sub

Sub LowerMIddleLeftStandup_hit:vpmtimer.pulsesw cLowerMiddleLeftStuandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub LowerMIddleLeftStandup_unhit:Controller.Switch(cLowerMiddleLeftStuandupSW)=0:End Sub

Sub LeftEjectRollover_hit:vpmtimer.pulsesw cLeftEjectRolloverSW:End Sub
Sub LeftEjectRollover_unhit:Controller.Switch(cLeftEjectRolloverSW)=0:End Sub

Sub RightEjectRollover_hit:vpmtimer.pulsesw cRightEjectRolloverSW:End Sub
Sub RightEjectRollover_unhit:Controller.Switch(cRightEjectRolloverSW)=0:End Sub



'------------------------------------------------------------------
'Handle Keyboard Inputs  
  
Sub Table1_KeyDown(ByVal keycode)
	If keycode = PlungerKey Then
		Plunger.PullBack
		PlaySound "plungerpull",0,1,0.25,0.25
	End If
If keycode = rightmagnasave then Dtarget7.isdropped=0
If keycode = leftmagnasave then Dtarget7.isdropped=1

	If keycode = 4 or keycode = 5 or keycode = 6 Then
		Playsound "fx_coin",0,1,0.25,0.25 
	end if
    vpmKeyDown(keycode)
End Sub



Sub Table1_KeyUp(ByVal keycode)
	vpmKeyUp(keycode)
	If keycode = PlungerKey Then
		Plunger.Fire
		PlaySound "plunger",0,1,0.25,0.25
	End If

End Sub
 
'---------------------
'Backglass
Sub Backglass_Timer()
If BGL1up.State=1 then BGR1up.SetValue(1) End If
If BGL1up.State=0 then BGR1up.SetValue(0) End If
If BGL2up.State=1 then BGR2up.SetValue(1) End If
If BGL2up.State=0 then BGR2up.SetValue(0) End If
If BGL3up.State=1 then BGR3up.SetValue(1) End If
If BGL3up.State=0 then BGR3up.SetValue(0) End If
If BGL4up.State=1 then BGR4up.SetValue(1) End If
If BGL4up.State=0 then BGR4up.SetValue(0) End If
If BGL1cp.State=1 then BGR1cp.SetValue(1) End If
If BGL1cp.State=0 then BGR1cp.SetValue(0) End If
If BGL2cp.State=1 then BGR2cp.SetValue(1) End If
If BGL2cp.State=0 then BGR2cp.SetValue(0) End If
If BGL3cp.State=1 then BGR3cp.SetValue(1) End If
If BGL3cp.State=0 then BGR3cp.SetValue(0) End If
If BGL4cp.State=1 then BGR4cp.SetValue(1) End If
If BGL4cp.State=0 then BGR4cp.SetValue(0) End If
If BGLbip.State=1 then BGRbip.SetValue(1) End If
If BGLbip.State=0 then BGRbip.SetValue(0) End If
If BGLmatch.State=1 then BGRmatch.SetValue(1) End If
If BGLmatch.State=0 then BGRmatch.SetValue(0) End If
If BGLgo.State=1 then BGRgo.SetValue(1) End If
If BGLgo.State=0 then BGRgo.SetValue(0) End If
If BGLsa.State=1 then BGRsa.SetValue(1) End If
If BGLsa.State=0 then BGRsa.SetValue(0) End If
If BGLhs.State=1 then BGRhs.SetValue(1) End If
If BGLhs.State=0 then BGRhs.SetValue(0) End If
If BGLtilt.State=1 then BGRtilt.SetValue(1) End If
If BGLtilt.State=0 then BGRtilt.SetValue(0) End If

End Sub

'--------------------------------------------------------------
'*********BALLKICKER************

Sub KBallSaveKicker_Hit()
	
		Me.kick 0, 35
		Playsound "SlingshotLeft"

End Sub


'--------------------------------------------------------------
' Play sounds when gates are Hit
Sub Gate3_Hit()
	Playsound "GateWire",0, Vol(ActiveBall), 0.05, 0.05
End Sub

Sub Gate1_Hit()
	Playsound "GateWire",0, Vol(ActiveBall), 0.05, 0.05:
End Sub

Sub Gate2_Hit()
	Playsound "GateWire",0, Vol(ActiveBall), 0.05, 0.05
End Sub

Sub BallReleaseGate_Hit()
	Playsound "GateWire",0, Vol(ActiveBall), 0.05, 0.05
End Sub




 '=========================================================
'                    LED Handling
'=========================================================
'Modified version of Scapino's LED code for Fathom
'and borrowed from Uncle Willy's VP9 Firepower
'
Dim SixDigitOutput(32)
Dim SevenDigitOutput(32)
Dim DisplayPatterns(11)
Dim DigStorage(32)


'Binary/Hex Pattern Recognition Array
DisplayPatterns(0) = 0		'0000000 Blank
DisplayPatterns(1) = 63		'0111111 zero
DisplayPatterns(2) = 6		'0000110 one
DisplayPatterns(3) = 91		'1011011 two
DisplayPatterns(4) = 79		'1001111 three
DisplayPatterns(5) = 102	'1100110 four
DisplayPatterns(6) = 109	'1101101 five
DisplayPatterns(7) = 125	'1111101 six
DisplayPatterns(8) = 7		'0000111 seven
DisplayPatterns(9) = 127	'1111111 eight
DisplayPatterns(10)= 111	'1101111 nine

'Assign 7-digit output to reels
Set SevenDigitOutput(0)  = P1D7
Set SevenDigitOutput(1)  = P1D6
Set SevenDigitOutput(2)  = P1D5
Set SevenDigitOutput(3)  = P1D4
Set SevenDigitOutput(4)  = P1D3
Set SevenDigitOutput(5)  = P1D2
Set SevenDigitOutput(6)  = P1D1

Set SevenDigitOutput(7)  = P2D7
Set SevenDigitOutput(8)  = P2D6
Set SevenDigitOutput(9)  = P2D5
Set SevenDigitOutput(10) = P2D4
Set SevenDigitOutput(11) = P2D3
Set SevenDigitOutput(12) = P2D2
Set SevenDigitOutput(13) = P2D1

Set SevenDigitOutput(14) = P3D7
Set SevenDigitOutput(15) = P3D6
Set SevenDigitOutput(16) = P3D5
Set SevenDigitOutput(17) = P3D4
Set SevenDigitOutput(18) = P3D3
Set SevenDigitOutput(19) = P3D2
Set SevenDigitOutput(20) = P3D1

Set SevenDigitOutput(21) = P4D7
Set SevenDigitOutput(22) = P4D6
Set SevenDigitOutput(23) = P4D5
Set SevenDigitOutput(24) = P4D4
Set SevenDigitOutput(25) = P4D3
Set SevenDigitOutput(26) = P4D2
Set SevenDigitOutput(27) = P4D1

Set SevenDigitOutput(28) = CrD2
Set SevenDigitOutput(29) = CrD1
Set SevenDigitOutput(30) = BaD2
Set SevenDigitOutput(31) = BaD1

Sub DisplayTimer7_Timer ' 7-Digit output
	On Error Resume Next
	If UseFlexDMD then FlexDMD.LockRenderThread
	Dim ChgLED,ii,chg,stat,num,obj,TempCount,temptext,adj

	ChgLED = Controller.ChangedLEDs(&HFF, &HFFFF) 'hex of binary (display 111111, or first 6 digits)

	If Not IsEmpty(ChgLED) Then
		For ii = 0 To UBound(ChgLED)
			num=chgLED(ii, 0) : chg = chgLED(ii, 1) : stat = chgLED(ii, 2)
			If UseFlexDMD then UpdateFlexChar num, stat
			If DesktopMode = True Then
				For TempCount = 0 to 10
					If stat = DisplayPatterns(TempCount) then
						If LedStatus = 2 Then SevenDigitOutput(chgLED(ii, 0)).SetValue(TempCount)
						DigStorage(chgLED(ii, 0)) = TempCount
					End If
					If stat = (DisplayPatterns(TempCount) + 128) then
						If LedStatus = 2 Then SevenDigitOutput(chgLED(ii, 0)).SetValue(TempCount)
						DigStorage(chgLED(ii, 0)) = TempCount
					End If
				Next
			End If
		Next
	End IF


	If UseFlexDMD then
		With FlexDMDScene

			.GetImage("P1_Mask").Visible = CBool(Controller.Lamp(50))
			.GetImage("P2_Mask").Visible = CBool(Controller.Lamp(51))
			.GetImage("P3_Mask").Visible = CBool(Controller.Lamp(52))
			.GetImage("P4_Mask").Visible = CBool(Controller.Lamp(53))

			.GetImage("P1_On").Visible = CBool(Controller.Lamp(57))
			.GetImage("P2_On").Visible = CBool(Controller.Lamp(58))
			.GetImage("P3_On").Visible = CBool(Controller.Lamp(59))
			.GetImage("P4_On").Visible = CBool(Controller.Lamp(60))

			.GetImage("GameOver").Visible = CBool(Controller.Lamp(62))

			
			If Controller.Lamp(64) = True And Controller.Lamp(60) = True Then 
				.GetLabel("TxtStatus").Text = ("FIREPOWER")
				.GetLabel("TxtBall").Visible = False
			ElseIf Controller.Lamp(63) = True Then 
				.GetLabel("TxtStatus").Text = ("FIRE AGAIN")
				.GetLabel("TxtBall").Visible = True
			ElseIf Controller.Lamp(64) = True Then 
				.GetLabel("TxtStatus").Text = ("HIGH SCORE")
				.GetLabel("TxtBall").Visible = False
			ElseIf Controller.Lamp(54) = True Then 
				.GetLabel("TxtStatus").Text = ("MATCH")
				.GetLabel("TxtBall").Visible = True
			ElseIf Controller.Lamp(60) = True Then 
				.GetLabel("TxtStatus").Text = ("TILT")
				.GetLabel("TxtBall").Visible = False
			ElseIf Controller.Lamp(55) = True Then 
				.GetLabel("TxtStatus").Text = ("BALL")
				.GetLabel("TxtBall").Visible = True
			Else
				.GetLabel("TxtStatus").Text = ("")
				.GetLabel("TxtBall").Visible = True
			End If


		End With
		FlexDMD.UnlockRenderThread
	End If
End Sub


'*DOF method for non rom controller tables by Arngrim****************
'*******Use DOF 1**, 1 to activate a ledwiz output*******************
'*******Use DOF 1**, 0 to deactivate a ledwiz output*****************
'*******Use DOF 1**, 2 to pulse a ledwiz output**********************
'Sub DOF(dofevent, dofstate) 
'	If B2SOn=True Then
'		If dofstate = 2 Then
'			Controller.B2SSetData dofevent, 1:Controller.B2SSetData dofevent, 0
'		Else
'			Controller.B2SSetData dofevent, dofstate
'		End If
'	End If
'End Sub
'********************************************************************

'*********************************************************************
'                 Positional Sound Playback Functions
'*********************************************************************

' Play a sound, depending on the X,Y position of the table element (especially cool for surround speaker setups, otherwise stereo panning only)
' parameters (defaults): loopcount (1), volume (1), randompitch (0), pitch (0), useexisting (0), restart (1))
' Note that this will not work (currently) for walls/slingshots as these do not feature a simple, single X,Y position
Sub PlayXYSound(soundname, tableobj, loopcount, volume, randompitch, pitch, useexisting, restart)
	PlaySound soundname, loopcount, volume, AudioPan(tableobj), randompitch, pitch, useexisting, restart, AudioFade(tableobj)
End Sub

' Similar subroutines that are less complicated to use (e.g. simply use standard parameters for the PlaySound call)
Sub PlaySoundAt(soundname, tableobj)
    PlaySound soundname, 1, 1, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

Sub PlaySoundAtBall(soundname)
    PlaySoundAt soundname, ActiveBall
End Sub


'*********************************************************************
'                     Supporting Ball & Sound Functions
'*********************************************************************

Function AudioFade(tableobj) ' Fades between front and back of the table (for surround systems or 2x2 speakers, etc), depending on the Y position on the table. "table1" is the name of the table
	Dim tmp
    tmp = tableobj.y * 2 / table1.height-1
    If tmp > 0 Then
		AudioFade = Csng(tmp ^10)
    Else
        AudioFade = Csng(-((- tmp) ^10) )
    End If
End Function

Function AudioPan(tableobj) ' Calculates the pan for a tableobj based on the X position on the table. "table1" is the name of the table
    Dim tmp
    tmp = tableobj.x * 2 / table1.width-1
    If tmp > 0 Then
        AudioPan = Csng(tmp ^10)
    Else
        AudioPan = Csng(-((- tmp) ^10) )
    End If
End Function

Function Vol(ball) ' Calculates the Volume of the sound based on the ball speed
    Vol = Csng(BallVel(ball) ^2 / 2000)
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
    Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
    BallVel = INT(SQR((ball.VelX ^2) + (ball.VelY ^2) ) )
End Function


'********************************************************************
'      JP's VP10 Rolling Sounds (+rothbauerw's Dropping Sounds)
'********************************************************************

Const tnob = 4 ' total number of balls
ReDim rolling(tnob)
InitRolling

Sub InitRolling
    Dim i
    For i = 0 to tnob
        rolling(i) = False
    Next
End Sub

Sub RollingTimer_Timer()
    Dim BOT, b
    BOT = GetBalls

    ' stop the sound of deleted balls
    For b = UBound(BOT) + 1 to tnob
        rolling(b) = False
        StopSound("fx_ballrolling" & b)
    Next

    ' exit the sub if no balls on the table
    If UBound(BOT) = -1 Then Exit Sub

    For b = 0 to UBound(BOT)
        ' play the rolling sound for each ball
        If BallVel(BOT(b) ) > 1 AND BOT(b).z < 30 Then
            rolling(b) = True
            PlaySound("fx_ballrolling" & b), -1, Vol(BOT(b)), AudioPan(BOT(b)), 0, Pitch(BOT(b)), 1, 0, AudioFade(BOT(b))
        Else
            If rolling(b) = True Then
                StopSound("fx_ballrolling" & b)
                rolling(b) = False
            End If
        End If

        ' play ball drop sounds
        If BOT(b).VelZ < -1 and BOT(b).z < 55 and BOT(b).z > 27 Then 'height adjust for ball drop sounds
            PlaySound "fx_ball_drop" & b, 0, ABS(BOT(b).velz)/17, AudioPan(BOT(b)), 0, Pitch(BOT(b)), 1, 0, AudioFade(BOT(b))
        End If
If BOT(b).z > 100 Then
PlaySound "fx_GlassHit" & b, 0, 1, AudioPan(BOT(b)), 0, Pitch(BOT(b)), 1, 0, AudioFade(BOT(b))
End If
    Next
End Sub

'**********************
' Ball Collision Sound
'**********************

Sub OnBallBallCollision(ball1, ball2, velocity)
	PlaySound("fx_collide"), 0, Csng(velocity) ^2 / 2000, AudioPan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
End Sub




'*************SUPPORTING SOUNDS************************

Sub Pins_Hit (idx)
	PlaySound "pinhit_low", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 0, 0
End Sub

Sub Targets_Hit (idx)
	PlaySound "target", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 0, 0
End Sub

Sub Switches_Hit (idx)
	PlaySound "metalhit_thin", 0, 0.75, AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Metals_Medium_Hit (idx)
	PlaySound "metalhit_medium", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Metals2_Hit (idx)
	PlaySound "metalhit2", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Rubbers_Hit(idx)
 	dim finalspeed
  	finalspeed=SQR(activeball.velx * activeball.velx + activeball.vely * activeball.vely)
 	If finalspeed > 20 then 
		PlaySound "fx_rubber2", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End if
	If finalspeed >= 6 AND finalspeed <= 20 then
 		RandomSoundRubber()
 	End If
End Sub

Sub Posts_Hit(idx)
 	dim finalspeed
  	finalspeed=SQR(activeball.velx * activeball.velx + activeball.vely * activeball.vely)
 	If finalspeed > 16 then 
		PlaySound "fx_rubber2", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End if
	If finalspeed >= 6 AND finalspeed <= 16 then
 		RandomSoundRubber()
 	End If
End Sub

Sub RandomSoundRubber()
	Select Case Int(Rnd*3)+1
		Case 1 : PlaySound "rubber_hit_1", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 2 : PlaySound "rubber_hit_2", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 3 : PlaySound "rubber_hit_3", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End Select
End Sub

Sub LeftFlipper_Collide(parm)
 	RandomSoundFlipper()
End Sub

Sub RightFlipper_Collide(parm)
 	RandomSoundFlipper()
End Sub

Sub RandomSoundFlipper()
	Select Case Int(Rnd*3)+1
		Case 1 : PlaySound "flip_hit_1", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 2 : PlaySound "flip_hit_2", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 3 : PlaySound "flip_hit_3", 0, Vol(ActiveBall), AudioPan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End Select
End Sub


'*********** BALL SHADOW *********************************
Dim BallShadow
BallShadow = Array (BallShadow1,BallShadow2,BallShadow3,BallShadow4)

Sub BallShadowUpdate_timer()
   Dim BOT, b
    BOT = GetBalls
    ' hide shadow of deleted balls
    If UBound(BOT)<(tnob-1) Then
        For b = (UBound(BOT) + 1) to (tnob-1)
            BallShadow(b).visible = 0
        Next
    End If
    ' exit the Sub if no balls on the table
    If UBound(BOT) = -1 Then Exit Sub
    ' render the shadow for each ball
    For b = 0 to UBound(BOT)
		BallShadow(b).X = BOT(b).X
		ballShadow(b).Y = BOT(b).Y + 10                       
        If BOT(b).Z > 20 and BOT(b).Z < 140 Then
            BallShadow(b).visible = 1
        Else
            BallShadow(b).visible = 0
        End If
if BOT(b).z > 30 Then 
ballShadow(b).height = BOT(b).Z - 20
ballShadow(b).opacity = 110
Else
ballShadow(b).height = BOT(b).Z - 24
ballShadow(b).opacity = 90
End If
    Next	
End Sub

 '**********************
'Flipper Shadows
'***********************
Sub RealTime_Timer
  lfs.RotZ = LeftFlipper.CurrentAngle
  rfs.RotZ = RightFlipper.CurrentAngle
End Sub



'*****************************
' Flex DMD Display - scutters
'*****************************
'**********************************************************
'  4*7 score + game indicators numeric segment to flexdmd display conversion
'**********************************************************
Dim FlexDMD
DIm FlexDMDDict
Dim FlexDMDScene
Dim ExternalEnabled
Dim Credit1, Credit2, Ball1, Ball2

Sub FlexDMD_Init() 'default/startup values

	'enable the timer for soring
	DisplayTimer7.enabled = True

	' flex dmd variables
	DIm FlexDMDFont
	'Dim FlexPath

	' populate the lookup dictionary for mapping display characters
	FlexDictionary_Init

	Set FlexDMD = CreateObject("FlexDMD.FlexDMD")
	If Not FlexDMD is Nothing Then
	
		FlexDMD.GameName = cGameName
		FlexDMD.TableFile = Table1.Filename & ".vpx"
		FlexDMD.RenderMode = 2
		FlexDMD.Width = 128
		FlexDMD.Height = 32
		FlexDMD.Clear = True
		FlexDMD.Run = True

		FlexDMD.LockRenderThread

		Set FlexDMDScene = FlexDMD.NewGroup("Scene")
		

		With FlexDMDScene
		
			'normal background
			.AddActor FlexDMD.NewImage("BackG", "FlexDMD.Resources.dmds.black.png")
			'populate background 
			.AddActor FlexDMD.NewFrame("Frame")
			.GetFrame("Frame").Visible = True
			Select Case FlexScoreColour
			Case 2
				.GetFrame("Frame").FillColor = vbBlue
				.GetFrame("Frame").BorderColor = vbBlue
			Case 3
				.GetFrame("Frame").FillColor = vbGreen
				.GetFrame("Frame").BorderColor = vbGreen
			Case 4
				.GetFrame("Frame").FillColor = vbRed
				.GetFrame("Frame").BorderColor = vbRed
			Case 5
				.GetFrame("Frame").FillColor = vbWhite
				.GetFrame("Frame").BorderColor = vbWhite
			Case 1
				.GetFrame("Frame").FillColor = vbYellow
				.GetFrame("Frame").BorderColor = vbYellow
			Case Else
				.GetFrame("Frame").FillColor = vbCyan
				.GetFrame("Frame").BorderColor = vbCyan
			End Select
			.GetFrame("Frame").Height = 32
			.GetFrame("Frame").Width= 128
			.GetFrame("Frame").Fill= True
			.GetFrame("Frame").Thickness= 1

			.AddActor FlexDMD.NewImage("Back","VPX.DMD_Frame")

			'28 score segment display holders
			dim i, pos
			pos = 1
			For i = 0 to 13
				Select Case i
					Case 0
						pos = 3
					Case 1,2,3
						pos = (i * 7) + 4
					Case 4,5,6
						pos = (i * 7) + 5
					Case 7
						pos = 66
					Case 8,9,10
						pos = (i * 7) + 18
					Case 11,12,13
						pos = (i * 7) + 19
				End Select
				'line 1
				.AddActor FlexDMD.NewImage("Seg" & cstr(i), "VPX.DMD_Space")
				.GetImage("Seg" & cstr(i)).SetAlignedPosition pos,3,0
				'line 2
				.AddActor FlexDMD.NewImage("Seg" & cstr(i + 14), "VPX.DMD_Space")
				.GetImage("Seg" & cstr(i + 14)).SetAlignedPosition pos,12,0
			Next 

			'add active players
			.AddActor FlexDMD.NewImage("P1_Mask", "VPX.DMD_PlayersOn1")
			.GetImage("P1_Mask").SetAlignedPosition 65,24,0
			.GetImage("P1_Mask").Visible = False
			.AddActor FlexDMD.NewImage("P2_Mask", "VPX.DMD_PlayersOn2")
			.GetImage("P2_Mask").SetAlignedPosition 65,24,0
			.GetImage("P2_Mask").Visible = False
			.AddActor FlexDMD.NewImage("P3_Mask", "VPX.DMD_PlayersOn3")
			.GetImage("P3_Mask").SetAlignedPosition 65,24,0
			.GetImage("P3_Mask").Visible = False
			.AddActor FlexDMD.NewImage("P4_Mask", "VPX.DMD_PlayersOn4")
			.GetImage("P4_Mask").SetAlignedPosition 65,24,0
			.GetImage("P4_Mask").Visible = False

			'game over
			.AddActor FlexDMD.NewImage("GameOver", "VPX.DMD_GameOver")
			.GetImage("GameOver").SetAlignedPosition 59,24,0
			.GetImage("GameOver").Visible = False

			'add active player
			.AddActor FlexDMD.NewImage("P1_On", "VPX.DMD_P1_On")
			.GetImage("P1_On").SetAlignedPosition 54,2,0
			.GetImage("P1_On").Visible = False
			.AddActor FlexDMD.NewImage("P2_On", "VPX.DMD_P2_On")
			.GetImage("P2_On").SetAlignedPosition 117,2,0
			.GetImage("P2_On").Visible = False
			.AddActor FlexDMD.NewImage("P3_On", "VPX.DMD_P3_On")
			.GetImage("P3_On").SetAlignedPosition 54,32,0
			.GetImage("P3_On").Visible = False
			.AddActor FlexDMD.NewImage("P4_On", "VPX.DMD_P4_On")
			.GetImage("P4_On").SetAlignedPosition 117,32,0
			.GetImage("P4_On").Visible = False

			Select Case FlexOtherTextColour
			Case 1
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbCyan, vbCyan, 0)
			Case 2
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbYellow, vbYellow, 0)
			Case 3
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbGreen, vbGreen, 0)
			Case 4
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbBlue, vbBlue, 0)
			Case 5
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbWhite, vbWhite, 0)
			Case Else
				Set FlexDMDFont = FlexDMD.NewFont("FlexDMD.Resources.teeny_tiny_pixls-5.fnt", vbRed, vbRed, 0)
			End Select

			'credits, ball info etc
			FlexDMDScene.AddActor(FlexDMD.NewLabel("TxtCredit", FlexDMDFont, ""))
			FlexDMDScene.GetLabel("TxtCredit").SetAlignedPosition 108, 25, 0 
	
			FlexDMDScene.AddActor(FlexDMD.NewLabel("TxtBall", FlexDMDFont, ""))
			FlexDMDScene.GetLabel("TxtBall").SetAlignedPosition 45,25,0

			FlexDMDScene.AddActor(FlexDMD.NewLabel("TxtStatus", FlexDMDFont, ""))
			FlexDMDScene.GetLabel("TxtStatus").SetAlignedPosition 3,25,0

		End With
	
		FlexDMD.Stage.AddActor FlexDMDScene
		
		FlexDMD.Show = True
		FlexDMD.UnlockRenderThread

	Else
		
		UseFlexDMD = 0
		DisplayTimer7.enabled = False
	
	End If

End Sub


Sub FlexDictionary_Init

	Set FlexDMDDict = CreateObject("Scripting.Dictionary")

	FlexDMDDict.Add 0, "VPX.DMD_Space"

	FlexDMDDict.Add 63, "VPX.DMD_F1_0"
	FlexDMDDict.Add 6, "VPX.DMD_F1_1"
	FlexDMDDict.Add 91, "VPX.DMD_F1_2"
	FlexDMDDict.Add 79, "VPX.DMD_F1_3"
	FlexDMDDict.Add 102, "VPX.DMD_F1_4"
	FlexDMDDict.Add 109, "VPX.DMD_F1_5"
	FlexDMDDict.Add 125, "VPX.DMD_F1_6"
	FlexDMDDict.Add 7, "VPX.DMD_F1_7"
	FlexDMDDict.Add 127,"VPX.DMD_F1_8"
	FlexDMDDict.Add 111,"VPX.DMD_F1_9"

	'alternative font values (actual led value +10 in lookup [no overlap])
	FlexDMDDict.Add 73, "VPX.DMD_F2_0"
	FlexDMDDict.Add 16, "VPX.DMD_F2_1"
	FlexDMDDict.Add 101, "VPX.DMD_F2_2"
	FlexDMDDict.Add 89, "VPX.DMD_F2_3"
	FlexDMDDict.Add 112, "VPX.DMD_F2_4"
	FlexDMDDict.Add 119, "VPX.DMD_F2_5"
	FlexDMDDict.Add 135, "VPX.DMD_F2_6"
	FlexDMDDict.Add 17, "VPX.DMD_F2_7"
	FlexDMDDict.Add 137,"VPX.DMD_F2_8"
	FlexDMDDict.Add 121,"VPX.DMD_F2_9"

	
End sub


Sub UpdateFlexChar(id, value)

	With FlexDMDScene

		If id < 28 Then
			If FlexScoreFont = 1 Then 
				if FlexDMDDict.Exists (value + 10) then
					.GetImage("Seg" & id).Bitmap = FlexDMD.NewImage("", FlexDMDDict.Item (value + 10)).Bitmap
				Else
					.GetImage("Seg" & id).Bitmap = FlexDMD.NewImage("", "VPX.DMD_Space").Bitmap
				End if
			Else
				if FlexDMDDict.Exists (value) then
					.GetImage("Seg" & id).Bitmap = FlexDMD.NewImage("", FlexDMDDict.Item (value)).Bitmap
				Else
					.GetImage("Seg" & id).Bitmap = FlexDMD.NewImage("", "VPX.DMD_Space").Bitmap
				End if
			End If
		ElseIf id < 32 Then
			''credit and ball indicators
			''these don't update often like score info so just use a select case to map from segment display to numeric value
			Dim i
			Select Case value
			Case 63 : i = "0"
			Case 6 : i = "1"
			Case 91 : i = "2"
			Case 79 : i = "3"
			Case 102 : i = "4"
			Case 109 : i = "5"
			Case 125 : i = "6"
			Case 7 : i = "7"
			Case 127 : i = "8"
			Case 111 : i = "9"
			Case Else : i = "0"
			End Select

			Select Case id
			Case 28	'credit digit 1
				Credit1 = i
			Case 29	'credit digit 2 
				Credit2 = i
			Case 30	
				Ball1 = i
			Case 31	
				Ball2 = i
			End Select
			If id < 30 Then
				.GetLabel("TxtCredit").Text = (Credit1 & Credit2) 
			ElseIf id < 32 Then
				.GetLabel("TxtBall").Text = (Ball1 & Ball2) 
			End if
			
		End If

	End With

End Sub
