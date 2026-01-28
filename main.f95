program MainProg
	implicit none
	real, parameter :: SODIUM_NERNST = 55
	real, parameter :: POTTASIUM_NERNST = -94
	real, parameter :: CALCIUM_NERNST = 129
	
	real, parameter :: GNA = 23.0
	real, parameter :: GSI = 0.09
	real, parameter :: GK = 0.705
	real, parameter :: GKP = 0.0183
	real, parameter :: GB = 0.00393
	
	real, parameter :: CAP = 1.0
	
	integer, parameter :: dp = selected_real_kind(15, 307)
	
	real :: I_stim
	real :: Voltage = -84
	real :: gateM = 0, gateH = 0, gateJ = 0
	real :: gateX = 0
	real :: gateD = 0, gateF = 0
	real :: currentNA, currentK,currentB,currentKP,currentBackground, currentTotal
	real :: currentSI
	real(dp) :: dt = 0.000001_dp
	real :: drivingForce
	real :: openProbability
	real(dp) :: currentTime = 0.0_dp
	integer :: currentTick = 0, fileTick = 0
	
	open(unit=10,file="output.txt", status="old",action="write")
	
	gateM = calculateAlphaSodiumM(Voltage) / (calculateAlphaSodiumM(Voltage) + calculateBetaSodiumM(Voltage))
	gateH = calculateAlphaSodiumH(Voltage) / (calculateAlphaSodiumH(Voltage) + calculateBetaSodiumH(Voltage))
	gateJ = calculateAlphaSodiumJ(Voltage) / (calculateAlphaSodiumJ(Voltage) + calculateBetaSodiumJ(Voltage))
	gateX = calculateXSteadyState(Voltage)
	gateD = calculateAlphaCalciumD(Voltage) / (calculateAlphaCalciumD(Voltage) + calculateBetaCalciumD(Voltage))
	gateF = calculateAlphaCalciumF(Voltage) / (calculateAlphaCalciumF(Voltage) + calculateBetaCalciumF(Voltage))
	
	do 
		gateM = gateM + (calculateAlphaSodiumM(Voltage) * (1.0 - gateM) - calculateBetaSodiumM(Voltage) * gateM) * dt
		gateH = gateH + (calculateAlphaSodiumH(Voltage) * (1.0 - gateH) - calculateBetaSodiumH(Voltage) * gateH) * dt
		gateJ = gateJ + (calculateAlphaSodiumJ(Voltage) * (1.0 - gateJ) - calculateBetaSodiumJ(Voltage) * gateJ) * dt
		gateX = gateX + ((calculateXSteadyState(Voltage) - gateX) / calculateXTimeConstant(Voltage)) * dt
		gateD = gateD + (calculateAlphaCalciumD(Voltage) * (1.0 - gateD) - calculateBetaCalciumD(Voltage) * gateD) * dt
		gateF = gateF + (calculateAlphaCalciumF(Voltage) * (1.0 - gateF) - calculateBetaCalciumF(Voltage) * gateF) * dt
		gateM = gateM*0.8
		openProbability = (gateM**3) * gateH * gateJ
		currentNA = GNA * openProbability * (Voltage - SODIUM_NERNST)
		currentK = GK * gateX * calculateXi(Voltage) * (Voltage - POTTASIUM_NERNST)
		currentSI = GSI * gateF * gateD * (Voltage - CALCIUM_NERNST)
		currentB  = GB * (Voltage - (-59.87))
		currentKP = GKP * (1.0 / (1.0 + exp((7.488 - Voltage) / 5.98))) * (Voltage - POTTASIUM_NERNST)

		currentBackground = currentB + currentKP
		
		if (currentTime >= 10.0 .and. currentTime <= 11.0) then
			I_stim = -110.0
		else if (currentTime >= 20.0 .and. currentTime <= 21.0) then
			I_stim = -80.0
		else
			I_stim = 0.0
		end if
		currentTotal = currentNA + currentK + currentBackground + currentSI + I_stim
		Voltage = Voltage - CurrentTotal/CAP * dt
		currentTime = currentTime + dt	
		if (currentTime >= 6.0) then
			currentTick = currentTick + 1
			if (fileTick == 4000) then
				write(10 ,*) Voltage, currentTime
				fileTick = 0
			else
				fileTick = fileTick + 1
			end if
		end if
		if (currentTick>=19000000) then
			call exit(1)
		end if
	end do

	contains

	function calculateAlphaSodiumM(V)
		real, intent(in) :: V
		real :: calculateAlphaSodiumM
		if (abs(V + 47.13) < 1.0e-6) then
			calculateAlphaSodiumM = 3.2
		else
			calculateAlphaSodiumM = 0.32 * (V + 47.13) / (1.0 - exp(-0.1 * (V + 47.13)))
		end if
	end function calculateAlphaSodiumM
	function calculateBetaSodiumM(V)
		real, intent(in) :: V
		real :: calculateBetaSodiumM
		calculateBetaSodiumM = 0.08*exp(-V/11.0)
	end function calculateBetaSodiumM
	function calculateAlphaSodiumH(V)
		real, intent(in) :: V
		real :: calculateAlphaSodiumH
		if (V<(-40)) then
			calculateAlphaSodiumH = 0.135 * exp((80+V)/(-6.8))
		else
			calculateAlphaSodiumH = 0
		end if
		
	end function calculateAlphaSodiumH
	function calculateBetaSodiumH(V)
		real, intent(in) :: V
		real :: calculateBetaSodiumH
		if (V<(-40)) then
			calculateBetaSodiumH = 3.56 * exp(0.079*V)+3.1*(10**5)*exp(0.35*V)
		else
			calculateBetaSodiumH = 1/(0.13*(1+exp((V+10.66)/(-11.1))))
		end if
	end function calculateBetaSodiumH

	function calculateAlphaSodiumJ(V)
		real, intent(in) :: v
		real :: calculateAlphaSodiumJ
		if (V<(-40)) then 
			calculateAlphaSodiumJ = ((-1.2714*(10**(-5))*exp(0.2444*V)-(3.474*(10**(-5)))*exp(-0.04391*V))*(V+37.78))/(1+exp(0.311*(V+79.23)))
		else
			calculateAlphaSodiumJ = 0
		end if
		
	end function calculateAlphaSodiumJ
	
	function calculateBetaSodiumJ(V)
		real, intent(in) :: v
		real :: calculateBetaSodiumJ
		
		if (V<(-40)) then
			calculateBetaSodiumJ = (0.1212*exp(-0.01052*V))/(1+exp(-0.1378*(V+40.14)))
		else 
			calculateBetaSodiumJ = (0.3*exp(-2.535*(10**(-7))*V))/(1+ exp(-0.1*(V+32)))
		end if 
		
	end function calculateBetaSodiumJ
	
	function calculateXSteadyState(V)
		real, intent(in) :: V
		real :: calculateXSteadyState
		calculateXSteadyState = 1/(1+exp((-(V+2.83))/12.1))
	end function calculateXSteadyState
	function calculateXTimeConstant(V)
		real, intent(in) :: v
		real :: calculateXTimeConstant
		
		calculateXTimeConstant = 1/(exp(-0.068*(V+3.8))+exp(0.022*(V-1.1)))
		
	end function calculateXTimeConstant
	
	function calculateXi(V)
		real, intent(in) :: V
		real :: calculateXi
		if (V > (-100)) then
			if (abs(V + 77.0) < 1.0e-6) then
				calculateXi = 2.837 * 0.04 / exp(0.04 * (-77.0 + 35.0))
			else
				calculateXi = 2.837 * ((exp(0.04*(V+77.0))-1.0) / ((V+77.0)*exp(0.04*(V+35.0))))
			end if
		else
			calculateXi = 1
		end if	
	end function calculateXi
	
	function calculateAlphaCalciumD(V)
		real, intent(in) :: V
		real :: calculateAlphaCalciumD
		
		calculateAlphaCalciumD = (0.095*exp(-0.01*(V-5)))/(1+exp(-0.072*(V-5)))
	end function calculateAlphaCalciumD
	function calculateBetaCalciumD(V)
		real, intent(in) :: V
		real :: calculateBetaCalciumD
		calculateBetaCalciumD = (0.07*exp(-0.017*(V+44)))/(1+exp(0.05*(V+44)))
	end function calculateBetaCalciumD
	function calculateAlphaCalciumF(V)
		real, intent(in) :: V
		real :: calculateAlphaCalciumF
		calculateAlphaCalciumF = (0.012*exp(-0.08*(V+28)))/(1+exp(0.15*(V+28))) 		
	end function calculateAlphaCalciumF
	function calculateBetaCalciumF(V)
		real, intent(in) :: V
		real :: calculateBetaCalciumF
		calculateBetaCalciumF = (0.0065*exp(-0.02*(V+30)))/(1+exp(-0.2*(V+30)))
	end function calculateBetaCalciumF
	
end program MainProg
