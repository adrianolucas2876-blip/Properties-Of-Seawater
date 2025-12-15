PROGRAM Specific_Volume_Anomaly_and_Density_Anomaly_of_Seawater
    IMPLICIT NONE

    ! --- VARIABEL LOOP & KONTROL ---
    INTEGER :: Tabel_Ke, I_S, I_P, I_T
    REAL :: S_List(4), T_List(5), Press_Val
    REAL :: S_in, T_in, P_bar
    
    ! --- VARIABEL HITUNGAN EOS-80 ---
    REAL :: SR, R1, R2, R3, R4
    REAL :: V350P, SVA, SIGMA_0
    REAL :: DR350, DR35P, DVAN
    REAL :: DK, K35, GAM, PK, KO, KW
    REAL :: A, B, C, D, E, AW, BW
    REAL :: A1, B1
    
    REAL :: R3500
    
    ! --- VARIABEL HASIL ---
    REAL :: Result_SVAN   
    REAL :: Result_SIGMA  
    REAL :: Result_V      
    
    ! --- VARIABEL STRING ---
    CHARACTER(LEN=15) :: str_out(5)
    INTEGER :: idx_dot

    ! --- INISIALISASI ---
    R3500 = 1028.1063
    
    ! Salinitas (0, 30, 35, 40)
    S_List(1) = 0.0;  S_List(2) = 30.0
    S_List(3) = 35.0; S_List(4) = 40.0
    
    ! Suhu (0, 10, 20, 30, 40)
    T_List(1) = 0.0;  T_List(2) = 10.0; T_List(3) = 20.0
    T_List(4) = 30.0; T_List(5) = 40.0

    PRINT *, "=========================================================================="
    PRINT *, "    EOS-80 (SVAN, DENSITY ANOMALY, SPECIFIC VOLUME)"
    PRINT *, "=========================================================================="
    PRINT *, " "

    ! ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    ! LOOP JENIS TABEL
    ! ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    DO Tabel_Ke = 1, 3
        
        PRINT *, " "
        PRINT *, "##########################################################################"
        IF (Tabel_Ke .EQ. 1) THEN
            PRINT *, "  TABEL 1: SPECIFIC VOLUME ANOMALY delta [1.0E-8 M**3/KG]"
        ELSE IF (Tabel_Ke .EQ. 2) THEN
            PRINT *, "  TABEL 2: DENSITY ANOMALY sigma [KG/M**3]"
        ELSE
            PRINT *, "  TABEL 3: SPECIFIC VOLUME V [1.0E-3 M**3/KG]"
        END IF
        PRINT *, "##########################################################################"

        ! LOOP SALINITAS
        DO I_S = 1, 4
            S_in = S_List(I_S)
            
            PRINT *, " "
            PRINT *, "--------------------------------------------------------------------------"
            WRITE(*, '(A, F4.0)') "                           SALINITY: ", S_in
            PRINT *, "PRESSURE      TEMPERATURE C  IPTS-68"
            PRINT *, "DECIBARS       0          10          20          30          40"
            PRINT *, "--------------------------------------------------------------------------"

            ! LOOP TEKANAN
            DO I_P = 0, 10
                Press_Val = REAL(I_P * 1000)
                P_bar = Press_Val / 10.0  ! Konversi ke Bar
                SR = SQRT(ABS(S_in))

                ! LOOP SUHU
                DO I_T = 1, 5
                    T_in = T_List(I_T)

                    ! --- 1. Density Anomaly 1 atm (SIGMA_0) ---
                    R1 = ((((6.536332E-9*T_in-1.120083E-6)*T_in+1.001685E-4)*T_in &
                         -9.095290E-3)*T_in+6.793952E-2)*T_in-28.263737
                    R2 = (((5.3875E-9*T_in-8.2467E-7)*T_in+7.6438E-5)*T_in &
                         -4.0899E-3)*T_in + 8.24493E-1
                    R3 = (-1.6546E-6*T_in+1.0227E-4)*T_in-5.72466E-3
                    R4 = 4.8314E-4
                    SIGMA_0 = (R4*S_in + R3*SR + R2)*S_in + R1
                    
                    ! --- 2. Specific Volume 1 atm (V350P Awal) ---
                    V350P = 1.0 / R3500
                    SVA = -SIGMA_0 * V350P / (R3500 + SIGMA_0)
                    
                    ! --- 3. High Pressure (Koreksi Tekanan) ---
                    E = (9.1697E-10*T_in + 2.0816E-8)*T_in - 9.9348E-7
                    BW = (5.2787E-8*T_in - 6.12293E-6)*T_in + 3.47718E-5
                    B = BW + E*S_in
                    D = 1.91075E-4
                    C = (-1.6078E-6*T_in - 1.0981E-5)*T_in + 2.2838E-3
                    AW = ((-5.77905E-7*T_in + 1.16092E-4)*T_in + 1.43713E-3)*T_in - 0.1194975
                    A = (D*SR + C)*S_in + AW
                    
                    B1 = (-5.3009E-4*T_in + 1.6483E-2)*T_in + 7.944E-2
                    A1 = ((-6.1670E-5*T_in + 1.09987E-2)*T_in - 0.603459)*T_in + 54.6746
                    KW = ((-5.155288E-5*T_in + 1.360477E-2)*T_in - 2.327105)*T_in + 148.4206
                    KW = KW*T_in - 1930.06
                    KO = (B1*SR + A1)*S_in + KW
                    
                    DK = (B*P_bar + A)*P_bar + KO
                    K35 = (5.03217E-5*P_bar + 3.359406)*P_bar + 21582.27
                    GAM = P_bar / K35
                    PK = 1.0 - GAM
                    
                    ! Update SVA ke Tekanan Tinggi
                    SVA = SVA*PK + (V350P + SVA)*P_bar*DK / (K35 * (K35 + DK))
                    
                    ! Update V350P ke Tekanan Tinggi (PENTING BUAT DENSITY!)
                    V350P = V350P * PK
                    
                    ! --- 4. HITUNG DENSITY ANOMALY (SIGMA) ---
    
                    ! DR350 = rho(35,0,0) - 1000
                    DR350 = 28.106331 
                    
                    ! DR35P = Suku tekanan untuk S=35, T=0
                    DR35P = GAM / V350P 
                    
                    ! DVAN = Suku koreksi anomali
                    DVAN = SVA / (V350P * (V350P + SVA))
                    
                    ! --- FORMAT OUTPUT ---
                    
                    IF (Tabel_Ke .EQ. 1) THEN
                        ! TABEL 1: SVAN (Format F10.2)
                        Result_SVAN = SVA * 1.0E+8
                        WRITE(str_out(I_T), '(F10.2)') Result_SVAN
                        
                    ELSE IF (Tabel_Ke .EQ. 2) THEN
                        ! TABEL 2: DENSITY (Format F10.4)
                        Result_SIGMA = DR350 + DR35P - DVAN
                        WRITE(str_out(I_T), '(F10.4)') Result_SIGMA
                        
                    ELSE
                        ! TABEL 3: VOLUME (Format F10.7)
                        Result_V = (V350P + SVA) * 1000.0
                        WRITE(str_out(I_T), '(F10.7)') Result_V
                    END IF

                    ! --- TRIK NOL (STRING) ---
                    idx_dot = INDEX(str_out(I_T), '.')
                    IF (idx_dot > 1) THEN
                        ! Cek Spasi sebelum titik
                        IF (str_out(I_T)(idx_dot-1:idx_dot-1) .EQ. ' ') THEN
                            str_out(I_T)(idx_dot-1:idx_dot-1) = '0'
                        END IF
                        ! Cek Minus sebelum titik (untuk angka negatif < 1)
                        IF (str_out(I_T)(idx_dot-1:idx_dot-1) .EQ. '-') THEN
                             str_out(I_T)(idx_dot-2:idx_dot-2) = '-'
                             str_out(I_T)(idx_dot-1:idx_dot-1) = '0'
                        END IF
                    END IF
                    
                END DO 

                ! CETAK BARIS
                WRITE(*, '(I6, 4X, A12, A12, A12, A12, A12)') &
                  INT(Press_Val), str_out(1), str_out(2), str_out(3), str_out(4), str_out(5)

            END DO 
        END DO 
    END DO 

END PROGRAM Specific_Volume_Anomaly_and_Density_Anomaly_of_Seawater