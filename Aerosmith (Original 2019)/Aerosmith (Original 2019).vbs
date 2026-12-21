'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
''''''''''''              Aerosmith Mod Vers 1.1 by Mussinger 2019                '''''''''''
'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
'   
'       ___________                  _____________                  ___________ 
'      (___        \________       //     /^\     \\       ________/        ___)
'         (____             \_____//     //^\\     \\_____/             ____)   
'             (____              //\__  // * \\  __/\\              ____)       
'                  (__           ||   \//_____\\/   ||           __)            
'                     (__        ||   //       \\   ||       ___)               
'                        (__     \\  //         \\  //    ___)                  
'                           (____ \\//_AEROSMITH_\\// ____)                     
'                                (_\\_____________//_)                          
'                                /__\_/\_/\/\_/\_/__\                           
'
'############################################################################################
'#######                                                                             ########
'#######                      BASED ON  FirePower   (Drop Target Mod)                ########
'#######                            (Williams 1980)                                  ########
'#######                                                                             ########
'############################################################################################

' Version 1.0 DarthMarino, Based on WED21's table
'
' Thanks To:
' GTXJoe for the Primative Collection
' Walamab for script help from his FirePower
' UncleReamus and Noah Fentz for some images from their VP9 FirePower
' Hauntfreaks for help in the planet redraw!
' Flupper for the physics starting point
' Every other author for their amazing work!
' Iron Maiden Mod by Siggi 2019



Option Explicit
Randomize

On Error Resume Next
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "You need the controller.vbs in order to run this table, available in the vp10 package"
On Error Goto 0

Const cGameName="frpwr_b7",UseSolenoids=1,UseLamps=1,UseGI=0,SSolenoidOn="SolOn",SSolenoidOff="SolOff", SCoin="coin"

Const BallSize = 52
Const Ballmass = 1.8

LoadVPM "01560000", "S6.VBS", 3.26

Dim T1Step,T2Step,T3Step,T4Step,T5Step,T6Step,topPWRStep,midPWRStep,BtmPWRStep,CTStep,DTMod
Dim trTrough

'-----------------------------------------------
'***********************************************
'
' T O G G L E   D R O P   T A R G E T   M O D   O P T I O N
'-----------------------------------------------------------
'To play with the drop target mod, set the below line to DTMod=1
'To play with the production targets, set the below line to DTMod-0
'***********************************************
'-----------------------------------------------

DTMod=1

'---------------------------------------------------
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
     SolCallback(2) = "DTLbank.soldropup"
     SolCallback(3) = "DTRbank.soldropup"
End If

'------------------------------------------------------------------
' Setup Solenoid Subs

Sub LeftEjectHole(enabled)
	if enabled Then
		KLeftEjectHole.Kick 180, 15
		controller.Switch(cLeftEjectHoleSW)=0
		Playsound "Popper_ball",0, 1*3, 0.1, 1
		Debug.print "KICK LEFT"
	end If 
End Sub

Sub RightEjectHole(enabled)
	if enabled Then
		KRightEjectHole.Kick 180,15
		Controller.Switch(cRightEjectHoleSW)=0
		Playsound "Popper_ball",0, 1*3, 0.1, 0.0
		Debug.print "KICK RIGHT"
	end If
End Sub

Sub UpperEjectHole(enabled)
	if enabled Then
		KUpperEjectHole.Kick -90,15
		Controller.Switch(cUpperRightEjectHoleSW)=0
	Playsound "Popper_ball",0, 1*3, 0.1, 0.5
		Debug.print "KICK UPPER"
    end if
End Sub

Sub CreditKnocker(enabled)
	if enabled then
	Playsound "knocker",0, 1, 0.1, 0.5
	'DOF 14,2
	end if
end Sub

'************************  Shake Scripting  *************************
'* Code adapted from Cirqus Voltaire from Dozer, Ninuzzu and Nfozzy *
'* Big thank you for this fabulous method, and thx to JPJ to show me*             
'********************************************************************

 Dim mMagnet, cBall, pMod, rmmod

 Set mMagnet = new cvpmMagnet
 With mMagnet
	.InitMagnet WobbleMagnet, 1.5
	.Size = 100
	.CreateEvents mMagnet
	.MagnetOn = True
 End With
 WobbleInit

 Sub RMShake
	cball.velx = cball.velx + rmball.velx*pMod
	cball.vely = cball.vely + rmball.vely*pMod
 End Sub

Sub RMShake2
	cball.velx = cball.velx + activeball.velx*.05
	cball.vely = cball.vely + activeball.vely*.05
 End Sub

Sub RM_Make_Hit()
RMShake2
End Sub

'Includes stripped down version of my reverse slope scripting for a single ball
 Dim ngrav, ngravmod, pslope, nslope, slopemod
 Sub WobbleInit
	pslope = Table1.SlopeMin +((Table1.SlopeMax - Table1.SlopeMin) * Table1.GlobalDifficulty)
	nslope = pslope
	slopemod = pslope + nslope
	ngravmod = 60/aWobbleTimer.interval
	ngrav = slopemod * .0905 * Table1.Gravity / ngravmod
	pMod = .15					'percentage of hit power transfered to captive wobble ball
	Set cBall = ckicker.createball:cball.image = "blank":ckicker.Kick 0,0:mMagnet.addball cball
	aWobbleTimer.enabled = 1
 End Sub

 Sub aWobbleTimer_Timer
	'BallShake.Enabled = RMBallInMagnet
	cBall.Vely = cBall.VelY-ngrav					'modifier for slope reversal/cancellation
	rmmod = (jester1.z+265.5)/265*.8				'.4 is a 40% modifier for ratio of ball movement to head movement
	jester1.rotx = 110 + (ckicker.y - cball.y)*rmmod
	jester1.rotz = 0+(cball.x - ckicker.x)*rmmod
	jester01.rotx = 110 + (ckicker.y - cball.y)*rmmod
	jester01.rotz = 0+(cball.x - ckicker.x)*rmmod
 End Sub




'*************  End Shake Scripting  ****************




'*******JESTER SPINER*********
'*****************************
'** enable ttTimer to spin  **
'*****************************
'****************By Mussinger*
'*****************************

Dim Jespin
Jespin = 40
ttTimer.interval = 30

Sub ttTimer_Timer
	if jespin > 1 then
	jester1.ObjRotZ = (jester1.ObjRotz + jespin)
	jester01.ObjRotZ = (jester01.ObjRotz + jespin)
	jespin = jespin -1
	else Jespin = 40
	ttTimer.Enabled = False
	end if
End Sub

'*******JESTER SPINER*********
'**********  END  ************


'*************************************************************
'*** Flupper flashers ****************************************
'*************************************************************

' copy the script below "Dim ... flasherlightx.IntensityScale = 0" and the sub for your flasher to your table
' for flashing the flasher use in the script: "FlashLevel1 = 1 : FlasherFlash1_Timer"
' this should also work for flashers with different levels from the rom, just use FlashLevel1 = xx from the rom (in the range 0-1)

Dim FlashLevel1, FlashLevel3, FlashLevel4
FlasherLight1.IntensityScale = 0
Flasherlight3.IntensityScale = 0
Flasherlight4.IntensityScale = 0


'*** white flasher ***
Sub FlasherFlash1_Timer()
	dim flashx3, matdim
	If not FlasherFlash1.TimerEnabled Then 
		FlasherFlash1.TimerEnabled = True
		FlasherFlash1.visible = 1
		FlasherLit1.visible = 1
	End If
	flashx3 = FlashLevel1 * FlashLevel1 * FlashLevel1
	Flasherflash1.opacity = 1000 * flashx3
	FlasherLit1.BlendDisableLighting = 10 * flashx3
	Flasherbase1.BlendDisableLighting =  flashx3
	FlasherLight1.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel1)
	FlasherLit1.material = "domelit" & matdim
	FlashLevel1 = FlashLevel1 * 0.85 - 0.01
	If FlashLevel1 < 0.15 Then
		FlasherLit1.visible = 0
	Else
		FlasherLit1.visible = 1
	end If
	If FlashLevel1 < 0 Then
		FlasherFlash1.TimerEnabled = False
		FlasherFlash1.visible = 0
	End If
End Sub


'*** blue flasher ***
Sub FlasherFlash3_Timer()
	dim flashx3, matdim
	If not Flasherflash3.TimerEnabled Then 
		Flasherflash3.TimerEnabled = True
		Flasherflash3.visible = 1
		Flasherlit3.visible = 1
	End If
	flashx3 = FlashLevel3 * FlashLevel3 * FlashLevel3
	Flasherflash3.opacity = 8000 * flashx3
	Flasherlit3.BlendDisableLighting = 10 * flashx3
	Flasherbase3.BlendDisableLighting =  flashx3
	Flasherlight3.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel3)
	Flasherlit3.material = "domelit" & matdim
	FlashLevel3 = FlashLevel3 * 0.85 - 0.01
	If FlashLevel3 < 0.15 Then
		Flasherlit3.visible = 0
	Else
		Flasherlit3.visible = 1
	end If
	If FlashLevel3 < 0 Then
		Flasherflash3.TimerEnabled = False
		Flasherflash3.visible = 0
	End If
End Sub

'*** blue flasher vertical (script is the same as for blue Flasher) ***
Sub FlasherFlash4_Timer()
	dim flashx3, matdim
	If not Flasherflash4.TimerEnabled Then 
		Flasherflash4.TimerEnabled = True
		Flasherflash4.visible = 1
		Flasherlit4.visible = 1
	End If
	flashx3 = FlashLevel4 * FlashLevel4 * FlashLevel4
	Flasherflash4.opacity = 8000 * flashx3
	Flasherlit4.BlendDisableLighting = 10 * flashx3
	Flasherbase4.BlendDisableLighting =  flashx3
	Flasherlight4.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel4)
	Flasherlit4.material = "domelit" & matdim
	FlashLevel4 = FlashLevel4 * 0.85 - 0.01
	If FlashLevel4 < 0.15 Then
		Flasherlit4.visible = 0
	Else
		Flasherlit4.visible = 1
	end If
	If FlashLevel4 < 0 Then
		Flasherflash4.TimerEnabled = False
		Flasherflash4.visible = 0
	End If
End Sub


'*************************************************************
'*** Flupper flashers ********* END **************************
'*************************************************************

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
    Playsound "IM_maiden_scream"
    RSling.Visible = 0
    RSling1.Visible = 1
    sling1.TransZ = -20
    RStep = 0
    RightSlingShot.TimerEnabled = 1
	FlashLevel1 = 1 : FlasherFlash1_Timer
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
    Playsound "IM_maiden_scream"
    LSling.Visible = 0
    LSling1.Visible = 1
    sling2.TransZ = -20
    LStep = 0
    LeftSlingShot.TimerEnabled = 1
	FlashLevel3 = 1 : FlasherFlash3_Timer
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
             .InitDrop Array(DTarget1, DTarget2, DTarget3), Array(17, 18, 19)
             .Initsnd "droptargetL", "resetdropL"
             .CreateEvents "dtLBank"
         End With
 
         set dtRBank = new cvpmdroptarget
         With dtRBank
             .InitDrop Array(DTarget4, DTarget5, DTarget6), Array(21, 22, 23)
             .Initsnd "droptargetR", "resetdropR"
             .CreateEvents "dtRBank"
         End With

Sub LBankReset(enabled)
 		If enabled Then
 			dtLBank.SolDropUp enabled
 		End If
 	End Sub
 
 	Sub RBankReset(enabled)
 		If enabled Then
 			dtRBank.SolDropUp enabled
 		End If
 End Sub

'Drop Target Reset Safeguards
Sub LTcheck_Timer()
If DTarget1.isdropped=1 and DTarget2.isdropped=1 and DTarget3.isdropped=1  then 
LTReset.Enabled=True
LTCheck.enabled=False
End If
End Sub
Sub RTcheck_Timer()
If DTarget4.isdropped=1 and DTarget5.isdropped=1 and DTarget6.isdropped=1 then 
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

'************* Multiball detec for sound **********
'*************************************By Mussinger*
dim MBon
MBon=0
dim Multisound
Multisound=0

Sub Multisafe1_Timer()
If MBon < 0 Then
   MBon = 0
End If
If MBon>1 Then
	Multisafe2.Enabled=True
	Multisound = Multisound + 1 
Else
	Multisound = 0
End If
 
 If Multisound = 1 Then
	Playsound "MMMULTI"
 End If
End Sub

Sub Multisafe2_Timer()
 Multisafe2.Enabled=False
End Sub
'************* Multiball detect END ****************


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
	Playsound "IM_no6"
	MBon=MBon-1
End Sub

Sub KLeftEjectHole_UnHit()
	controller.Switch(cLeftEjectHoleSW)=0
	MBon=MBon+1
End Sub

Sub KRightEjectHole_Hit()
	controller.Switch(cRightEjectHoleSW)=1
    Playsound "IM_we_want"
	MBon=MBon-1
End Sub

Sub KRightEjectHole_UnHit()
	controller.Switch(cRightEjectHoleSW)=0
	MBon=MBon+1
End Sub

Sub KUpperEjectHole_Hit()
	controller.Switch(cUpperRightEjectHoleSW)=1
    Playsound "IM_free_man"
	MBon=MBon-1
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
		FlashLevel1 = 1 : FlasherFlash1_Timer
		FlashLevel3 = 1 : FlasherFlash3_Timer
		FlashLevel4 = 1 : FlasherFlash4_Timer
	Else	
		LFire1.State = LightStateOff
		LFire2.State = LightStateOff
		LPower1.State = LightStateOff
		LPower2.State = LightStateOff
	End If
End Sub
'--------------------------------------------------------------------------------------
' MUSIC PLAYER

Dim musicNum
Sub music_hit()
    If musicNum = 0 then PlayMusic "Aerosmith v1_1 - 0.mp3" End If
	If musicNum = 1 then PlayMusic "Aerosmith v1_1 - 1.mp3" End If
	If musicNum = 2 then PlayMusic "Aerosmith v1_1 - 2.mp3" End If
    If musicNum = 3 then PlayMusic "Aerosmith v1_1 - 3.mp3" End If
    If musicNum = 4 then PlayMusic "Aerosmith v1_1 - 4.mp3" End If
    If musicNum = 5 then PlayMusic "Aerosmith v1_1 - 5.mp3" End If
    If musicNum = 6 then PlayMusic "Aerosmith v1_1 - 6.mp3" End If
    If musicNum = 7 then PlayMusic "Aerosmith v1_1 - 7.mp3" End If
    If musicNum = 8 then PlayMusic "Aerosmith v1_1 - 8.mp3" End If
    If musicNum = 9 then PlayMusic "Aerosmith v1_1 - 9.mp3" End If
    If musicNum = 10 then PlayMusic "Aerosmith v1_1 - 10.mp3" End If
    If musicNum = 11 then PlayMusic "Aerosmith v1_1 - 11.mp3" End If
    If musicNum = 12 then PlayMusic "Aerosmith v1_1 - 12.mp3" End If

    musicNum = (musicNum + 1) mod 13
End Sub
Sub musicup_hit()
	If musicNum > 13 Then musicNum = 0 End if
    If musicNum = 0 then PlayMusic "Aerosmith v1_1 - 0.mp3" End If
	If musicNum = 1 then PlayMusic "Aerosmith v1_1 - 1.mp3" End If
	If musicNum = 2 then PlayMusic "Aerosmith v1_1 - 2.mp3" End If
    If musicNum = 3 then PlayMusic "Aerosmith v1_1 - 3.mp3" End If
    If musicNum = 4 then PlayMusic "Aerosmith v1_1 - 4.mp3" End If
    If musicNum = 5 then PlayMusic "Aerosmith v1_1 - 5.mp3" End If
    If musicNum = 6 then PlayMusic "Aerosmith v1_1 - 6.mp3" End If
    If musicNum = 7 then PlayMusic "Aerosmith v1_1 - 7.mp3" End If
    If musicNum = 8 then PlayMusic "Aerosmith v1_1 - 8.mp3" End If
    If musicNum = 9 then PlayMusic "Aerosmith v1_1 - 9.mp3" End If
    If musicNum = 10 then PlayMusic "Aerosmith v1_1 - 10.mp3" End If
    If musicNum = 11 then PlayMusic "Aerosmith v1_1 - 11.mp3" End If
    If musicNum = 12 then PlayMusic "Aerosmith v1_1 - 12.mp3" End If
End Sub
Sub musicdown_hit()
	If musicNum < 0 Then musicNum = 13 End if
    If musicNum = 0 then PlayMusic "Aerosmith v1_1 - 0.mp3" End If
	If musicNum = 1 then PlayMusic "Aerosmith v1_1 - 1.mp3" End If
	If musicNum = 2 then PlayMusic "Aerosmith v1_1 - 2.mp3" End If
    If musicNum = 3 then PlayMusic "Aerosmith v1_1 - 3.mp3" End If
    If musicNum = 4 then PlayMusic "Aerosmith v1_1 - 4.mp3" End If
    If musicNum = 5 then PlayMusic "Aerosmith v1_1 - 5.mp3" End If
    If musicNum = 6 then PlayMusic "Aerosmith v1_1 - 6.mp3" End If
    If musicNum = 7 then PlayMusic "Aerosmith v1_1 - 7.mp3" End If
    If musicNum = 8 then PlayMusic "Aerosmith v1_1 - 8.mp3" End If
    If musicNum = 9 then PlayMusic "Aerosmith v1_1 - 9.mp3" End If
    If musicNum = 10 then PlayMusic "Aerosmith v1_1 - 10.mp3" End If
    If musicNum = 11 then PlayMusic "Aerosmith v1_1 - 11.mp3" End If
    If musicNum = 12 then PlayMusic "Aerosmith v1_1 - 12.mp3" End If
End Sub
'--------------------------------------------------------------------------------------------
'SOUNDS

  Sub TR_Drain_hit() Playsound "IM_ha"
	MBon=MBon-1
  End Sub

  Sub TR_leftout_hit() Playsound "IM_nuuff": 	End Sub

  Sub TR_leftorb_hit() Playsound "IM_scream" : 	 ttTimer.Enabled = True :  End Sub

  Sub TR_rightout_hit() Playsound "IM_woe" : 	End Sub

  Sub Target7_hit() Playsound "IM_ai" : 	  	End Sub

  Sub Target8_hit() Playsound "IM_ai" : 	 	End Sub

  Sub Target9_hit() Playsound "IM_nifnif" :		End Sub

  Sub Target10_hit() Playsound "IM_nifnif" :	End Sub


    playsound "IM_intro"

Sub Table1_Init()
	vpmInit Me
	With Controller      
 		  .GameName = cGameName
          If Err Then MsgBox "Can't start Game " & cGameName & vbNewLine & Err.Description:Exit Sub
          .SplashInfoLine = "Firepower Williams 1980" & vbNewLine & "Created for VPX by WED21 - Aerosmith Mod By Mussinger"
          .Games(cGameName).Settings.Value("sound") = 0
          .HandleKeyboard = 0
          .ShowTitle = 0
          .ShowFrame = 0
          .HandleMechanics = 0
		  .ShowDMDOnly = 1
		  .Hidden = 0
 		 .dip(0)=&h02  'Set to usa
          On Error Resume Next
         ' .Run GetPlayerHWnd
          If Err Then MsgBox Err.Description
          On Error Goto 0
      End With
		Controller.Run	
PinMameTimer.enabled = 1
vpmMapLights AllLights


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
	DisplayTimer7.enabled = False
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
Multisafe1.Enabled=True
TopPOWERTarget.image="FirePowerTarget"
MiddlePOWERTarget.image="FirePowerTarget"
BottomPOWERTarget.image="FirePowerTarget"
End If
TargetSetup.Enabled=0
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


Sub LeftInsideRollover_hit:vpmtimer.pulsesw cLeftInsideRolloverSW:Playsound "IM_flop":End Sub
Sub LeftInsideRollover_unhit:Controller.Switch(cLeftInsideRolloverSW)=0:End Sub



Sub UpperMiddleLeftStandup_hit:vpmtimer.pulsesw cUpperMiddleLeftStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub UpperMiddleLeftStandup_unhit:Controller.Switch(cUpperMiddleLeftStandupSW)=0:End Sub

Sub Spinner_Spin:vpmTimer.PulseSw cSpinnerSW:PlaySound "fx_spinner",0,.5,0,0,25
		FlashLevel3 = 1 : FlasherFlash3_Timer
		FlashLevel4 = 1 : FlasherFlash4_Timer
End Sub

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
	vpmTimer.PulseSw cTarget1SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_E"
	 ttTimer.Enabled = True 
		FlashLevel4 = 1 : FlasherFlash4_Timer
End Sub


Sub DTarget2_hit()
	vpmTimer.PulseSw cTarget2SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_D"
	 ttTimer.Enabled = True 
		FlashLevel3 = 1 : FlasherFlash3_Timer
End Sub

Sub DTarget3_hit()
	vpmTimer.PulseSw cTarget3SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_W"
	 ttTimer.Enabled = True 
		FlashLevel4 = 1 : FlasherFlash4_Timer
End Sub


Sub DTarget4_hit()
	vpmTimer.PulseSw cTarget4SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_A"
	 ttTimer.Enabled = True 
		FlashLevel3 = 1 : FlasherFlash3_Timer
End Sub


Sub DTarget5_hit()
	vpmTimer.PulseSw cTarget5SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_R"
	 ttTimer.Enabled = True 
		FlashLevel4 = 1 : FlasherFlash4_Timer
End Sub

Sub DTarget6_hit()
	vpmTimer.PulseSw cTarget6SW
	Playsound "Target", 0, 1, 0.1, 0.05
    Playsound "IM_D"
	 ttTimer.Enabled = True 
		FlashLevel3 = 1 : FlasherFlash3_Timer
End Sub


Sub TopPowerTarget_hit()
	vpmTimer.PulseSw cTopPOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
    Playsound "IM_maiden"
    ttTimer.Enabled = True 
	FlashLevel1 = 1 : FlasherFlash1_Timer
End Sub


Sub MIddlePOWERTarget_hit()
	vpmTimer.PulseSw cMiddlePOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
    Playsound "IM_maiden"
    ttTimer.Enabled = True 
	FlashLevel1 = 1 : FlasherFlash1_Timer
End Sub


Sub BottomPOWERTarget_hit()
	vpmTimer.PulseSw cBottomPOWERTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
    Playsound "IM_maiden"
    ttTimer.Enabled = True 
	FlashLevel1 = 1 : FlasherFlash1_Timer
End Sub


Sub TopCenterTarget_hit()
	vpmTimer.PulseSw  cTopCenterTargetSW
	Playsound "Target",0, 1, 0.1, 0.05
    Playsound "IM_solo"
    ttTimer.Enabled = True 
	FlashLevel1 = 1 : FlasherFlash1_Timer
	FlashLevel3 = 1 : FlasherFlash3_Timer
	FlashLevel4 = 1 : FlasherFlash4_Timer
End Sub

Sub Bumper4_hit:vpmTimer.PulseSw cBottomLeftBumperSW:Playsound "Fx_Bumper1",0, 1, 0.05, 0.05:Playsound "IM_bumpers" 
ttTimer.Enabled = True :End Sub

Sub Bumper1_hit:vpmTimer.PulseSw cTopLeftBumperSW:Playsound "Fx_Bumper2",0, 1, 0.05, 0.05:Playsound "IM_bumpers" 
ttTimer.Enabled = True :End Sub

Sub Bumper2_hit:vpmTimer.PulseSw cTopRightBumperSW:Playsound "Fx_Bumper3",0, 1, 0.05, 0.05:Playsound "IM_bumpers" 
ttTimer.Enabled = True :End Sub

Sub Bumper3_hit:vpmTimer.PulseSw cBottomRightBumperSW:Playsound "Fx_Bumper4",0, 1, 0.05, 0.05:Playsound "IM_bumpers" 
 ttTimer.Enabled = True :End Sub




Sub FRollover_hit:vpmtimer.pulsesw cFRolloverSW:Playsound "IM_I" : End Sub
Sub FRollover_unhit:Controller.Switch(cFRolloverSW)=0:End Sub

Sub IRollover_hit:vpmtimer.pulsesw cIRolloverSW:Playsound "IM_R" : End Sub
Sub IRollover_unhit:Controller.Switch(cIRolloverSW)=0:End Sub

Sub RRollover_hit:vpmtimer.pulsesw cRRolloverSW:Playsound "IM_O" : End Sub
Sub RRollover_unhit:Controller.Switch(cRRolloverSW)=0:End Sub

Sub ERollover_hit:vpmtimer.pulsesw cERolloverSW:Playsound "IM_N" : End Sub
Sub ERollover_unhit:Controller.Switch(cERolloverSW)=0:End Sub


Sub LowerTopRightStandup_hit:vpmtimer.pulsesw cLowerTopRightStnadupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub LowerTopRightStandup_unhit:Controller.Switch(cLowerTopRightStnadupSW)=0:End Sub

Sub MiddleRightStandup_hit:vpmtimer.pulsesw cMIddleRightStandupSW:Playsound "rubber_hit_3", 0, 1, -0.09, 0.09:End Sub
Sub MiddleRightStandup_unhit:Controller.Switch(cMIddleRightStandupSW)=0:End Sub


Sub RightInsideRollover_hit:vpmtimer.pulsesw cRightInsideRolloverSw:Playsound "IM_flop":End Sub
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
	if keycode = RightMagnaSave Then
		musicNum = musicNum+1
		musicup_hit()
	End If
	if keycode = LeftMagnaSave Then
		musicNum = musicNum-1
		musicdown_hit()
	End If
	If keycode = PlungerKey Then
		Plunger.PullBack
		PlaySound "plungerpull",0,1,0.25,0.25
	End If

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
        Playsound "IM_666"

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
	MBon=MBon+1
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
	Dim ChgLED,ii,chg,stat,obj,TempCount,temptext,adj

	ChgLED = Controller.ChangedLEDs(&HFF, &HFFFF) 'hex of binary (display 111111, or first 6 digits)

	If Not IsEmpty(ChgLED) Then
		For ii = 0 To UBound(ChgLED)
			chg = chgLED(ii, 1) : stat = chgLED(ii, 2)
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
		Next
	End IF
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



' *********************************************************************
'                      Supporting Ball & Sound Functions
' *********************************************************************

Function Vol(ball) ' Calculates the Volume of the sound based on the ball speed
    Vol = Csng(BallVel(ball) ^2 / 2000)
End Function

Function Pan(ball) ' Calculates the pan for a ball based on the X position on the table. "table1" is the name of the table
    Dim tmp
    tmp = ball.x * 2 / table1.width-1
    If tmp > 0 Then
        Pan = Csng(tmp ^10)
    Else
        Pan = Csng(-((- tmp) ^10) )
    End If
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
    Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
    BallVel = INT(SQR((ball.VelX ^2) + (ball.VelY ^2) ) )
End Function



'*****************************************
'      JP's VP10 Rolling Sounds
'*****************************************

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

	' play the rolling sound for each ball
    For b = 0 to UBound(BOT)
        If BallVel(BOT(b) ) > 1 AND BOT(b).z < 30 Then
            rolling(b) = True
            PlaySound("fx_ballrolling" & b), -1, Vol(BOT(b) ), Pan(BOT(b) ), 0, Pitch(BOT(b) ), 1, 0	
		Else
            If rolling(b) = True Then
                StopSound("fx_ballrolling" & b)
                rolling(b) = False
            End If
        End If
    Next
End Sub

'**********************
' Ball Collision Sound
'**********************

Sub OnBallBallCollision(ball1, ball2, velocity)
	PlaySound("fx_collide"), 0, Csng(velocity) ^2 / 500, Pan(ball1), 0, Pitch(ball1), 0, 0
End Sub



'*************SUPPORTING SOUNDS************************

Sub Pins_Hit (idx)
	PlaySound "pinhit_low", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 0, 0
End Sub

Sub Targets_Hit (idx)
	PlaySound "target", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 0, 0
End Sub

Sub Switches_Hit (idx)
	PlaySound "metalhit_thin", 0, 0.75, Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Metals_Medium_Hit (idx)
	PlaySound "metalhit_medium", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Metals2_Hit (idx)
	PlaySound "metalhit2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
End Sub

Sub Rubbers_Hit(idx)
 	dim finalspeed
  	finalspeed=SQR(activeball.velx * activeball.velx + activeball.vely * activeball.vely)
 	If finalspeed > 20 then 
		PlaySound "fx_rubber2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End if
	If finalspeed >= 6 AND finalspeed <= 20 then
 		RandomSoundRubber()
 	End If
End Sub

Sub Posts_Hit(idx)
 	dim finalspeed
  	finalspeed=SQR(activeball.velx * activeball.velx + activeball.vely * activeball.vely)
 	If finalspeed > 16 then 
		PlaySound "fx_rubber2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End if
	If finalspeed >= 6 AND finalspeed <= 16 then
 		RandomSoundRubber()
 	End If
End Sub

Sub RandomSoundRubber()
	Select Case Int(Rnd*3)+1
		Case 1 : PlaySound "rubber_hit_1", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 2 : PlaySound "rubber_hit_2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 3 : PlaySound "rubber_hit_3", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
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
		Case 1 : PlaySound "flip_hit_1", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 2 : PlaySound "flip_hit_2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
		Case 3 : PlaySound "flip_hit_3", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0
	End Select
End Sub


'*********** BALL SHADOW *********************************
Dim BallShadow
BallShadow = Array (BallShadow1,BallShadow2,BallShadow3,BallShadow4)

Sub BallShadowUpdate_timer()
    Dim BOT, b
    BOT = GetBalls
    If UBound(BOT) = -1 Then Exit Sub
    ' render the shadow for each ball
    For b = 0 to UBound(BOT)
        If BOT(b).X < Table1.Width/2 Then
            BallShadow(b).X = ((BOT(b).X) - (Ballsize/6) + ((BOT(b).X - (Table1.Width/2))/7)) + 10
        Else
            BallShadow(b).X = ((BOT(b).X) + (Ballsize/6) + ((BOT(b).X - (Table1.Width/2))/7)) - 10
        End If
        ballShadow(b).Y = BOT(b).Y + 20
        If BOT(b).Z > 20 Then
            BallShadow(b).visible = 1
        Else
            BallShadow(b).visible = 0
        End If
    Next
End Sub

Sub Table1_Exit()

Controller.Games(cGameName).Settings.Value("sound") = 1:Controller.Stop
End Sub