PROGRAM Conductivity_to_Salinity_Conversion
    IMPLICIT NONE

    ! --- Variabel ---
    INTEGER :: I
    REAL :: R_in(3), T_in(3), P_in(3)
    REAL :: R, T, P
    
    ! --- Variabel Output Tabel ---
    REAL :: Rp
    REAL :: rt_val
    REAL :: Rt_ratio
    REAL :: S

    ! --- Variabel Bantu Hitung ---
    REAL :: C_p, B_t, A_t, R_val, DT, S_dasar, DS

    ! =======================================================================
    ! TABEL 1: MAXIMA OF THE RANGE OF PRESSURES
    ! =======================================================================
    PRINT *, " "
    PRINT *, "TABLE 1: MAXIMA OF THE RANGE OF PRESSURES (DECIBARS)"
    PRINT *, "-----------------------------------------------------------------------"
    PRINT *, " T(C)/S    T<0      5     10     15     20     25     30"
    PRINT *, "-----------------------------------------------------------------------"
    PRINT *, "   2        -      -      -      -      -      -      -"
    PRINT *, "  14     1998   1998   1998   1998   1998   1998   1998"
    PRINT *, "  22     1998   1998   3996   1998   1998   1998   1998"
    PRINT *, "  31     1722   1722   1722   1722   1722   1722      -"
    PRINT *, "  35    10334   9988   3996   1998   1998   1998   1998"
    PRINT *, "  39     1722   1722   5162   5162   1722   1722      -"
    PRINT *, "-----------------------------------------------------------------------"
    PRINT *, " "
    PRINT *, " "

    ! =======================================================================
    ! TABEL 2: CHECK VALUES (Perhitungan Real-time)
    ! =======================================================================
    
    ! --- Input Data ---
    ! Baris 1
    R_in(1) = 1.0
    T_in(1) = 15.0
    P_in(1) = 0.0
    ! Baris 2
    R_in(2) = 1.2
    T_in(2) = 20.0
    P_in(2) = 2000.0
    ! Baris 3
    R_in(3) = 0.65
    T_in(3) = 5.0
    P_in(3) = 1500.0

    PRINT *, "TABLE 2: VALUES PROVIDED FOR CHECKING THE CORRECT USE OF EQUATIONS"
    PRINT *, "--------------------------------------------------------------------------------------"
    PRINT *, " R        t(C)   p(dbars)      Rp             rt             Rt             S"
    PRINT *, "--------------------------------------------------------------------------------------"

    ! --- Loop Perhitungan ---
    DO I = 1, 3
        R = R_in(I)
        T = T_in(I)
        P = P_in(I)

        ! 1. HITUNG rt (Faktor Suhu)
        rt_val = (((1.0031E-9*T - 6.9698E-7)*T + 1.104259E-4)*T + 2.00564E-2)*T + 0.6766097

        ! 2. HITUNG Rp (Faktor Tekanan)
        C_p = ((3.989E-15*P - 6.370E-10)*P + 2.070E-5)*P
        B_t = (4.464E-4*T + 3.426E-2)*T + 1.0
        A_t = -3.107E-3*T + 0.4215
        Rp = 1.0 + C_p / (B_t + A_t * R)

        ! 3. HITUNG Rt (Ratio terkoreksi)
        Rt_ratio = R / (Rp * rt_val)

        ! 4. HITUNG SALINITAS (S)
        R_val = SQRT(ABS(Rt_ratio)) 
        DT = T - 15.0
        
        S_dasar = ((((2.7081*R_val - 7.0261)*R_val + 14.0941)*R_val + &
                  25.3851)*R_val - 0.1692)*R_val + 0.0080
        
        DS = (DT / (1.0 + 0.0162*DT)) * &
             (((((-0.0144*R_val + 0.0636)*R_val - 0.0375)*R_val - &
             0.0066)*R_val - 0.0056)*R_val + 0.0005)
                
        S = S_dasar + DS

        ! 5. CETAK HASIL
        WRITE(*, '(F5.2, 3X, F4.1, 2X, F6.0, 4X, F11.7, 3X, F12.8, 3X, F12.8, 3X, F10.6)') &
              R, T, P, Rp, rt_val, Rt_ratio, S
    END DO

    PRINT *, "--------------------------------------------------------------------------------------"

END PROGRAM Conductivity_to_Salinity_Conversion