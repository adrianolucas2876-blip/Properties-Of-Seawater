PROGRAM Salinity_to_Conductivity_Ratio_Conversion

    IMPLICIT NONE

    ! ==============================================================================
    ! DEKLARASI VARIABEL 
    ! ==============================================================================
    
    ! --- Variabel Loop ---
    INTEGER :: I, J, K, N_iter
    
    ! --- Variabel Input Data ---
    REAL :: T_List(5)          ! Suhu sama buat kedua tabel
    REAL :: R_List_1(4)        ! Input buat Tabel 1 (Cond Ratio)
    REAL :: S_List_2(4)        ! Input buat Tabel 2 (Salinity)
    
    ! --- Variabel Sementara ---
    REAL :: Val_Target, T_val, P_val, DT
    REAL :: rt_val, C_p, B_t, A_t, Rp, Rt_ratio
    REAL :: R_val, S_dasar, DS, S_result
    REAL :: RT_guess, SI_calc, DS_calc, DIFF
    REAL :: RTT, AT, BT, CP, R_final
    
    ! --- Variabel String (Buat nampilin angka 0 di depan koma) ---
    CHARACTER(LEN=12) :: str_out(5)
    INTEGER :: idx_dot

    ! --- DEFINISI RUMUS MATEMATIKA (STATEMENT FUNCTIONS) ---
    ! Ditaruh paling atas biar bisa dipake bareng-bareng
    REAL :: SAL_F, DSAL_F, RT35_F
    REAL :: C_poly, B_poly, A_poly
    REAL :: x_r, x_t, P_in, T_in

    ! 1. Rumus Salinitas PSS-78
    SAL_F(x_r,x_t) = ((((2.7081*x_r-7.0261)*x_r+14.0941)*x_r+25.3851)* &
                     x_r-0.1692)*x_r+0.0080 + &
                     (x_t/(1.0+0.0162*x_t))*(((((-0.0144*x_r+ &
                     0.0636)*x_r-0.0375)*x_r-0.0066)*x_r-0.0056)*x_r+0.0005)

    ! 2. Turunan Salinitas (Buat Iterasi Tabel 2)
    DSAL_F(x_r,x_t) = ((((13.5405*x_r-28.1044)*x_r+42.2823)*x_r+ &
                      50.7702)*x_r-0.1692) + &
                      (x_t/(1.0+0.0162*x_t))*((((-0.072*x_r+0.2544)* &
                      x_r-0.1125)*x_r-0.0132)*x_r-0.0056)

    ! 3. rt (Fungsi Suhu)
    RT35_F(x_t) = (((1.0031E-9*x_t-6.9698E-7)*x_t+1.104259E-4)* &
                  x_t+2.00564E-2)*x_t + 0.6766097

    ! 4. Polinomial Tekanan
    C_poly(P_in) = ((3.989E-15*P_in-6.370E-10)*P_in+2.070E-5)*P_in
    B_poly(T_in) = (4.464E-4*T_in+3.426E-2)*T_in + 1.0
    A_poly(T_in) = -3.107E-3*T_in + 0.4215

    ! ==============================================================================
    ! INISIALISASI DATA
    ! ==============================================================================
    ! Suhu (0, 10, 20, 30, 40)
    T_List(1) = 0.0;  T_List(2) = 10.0; T_List(3) = 20.0
    T_List(4) = 30.0; T_List(5) = 40.0
    
    ! Input Tabel 1 (Cond Ratio pojok kanan atas)
    R_List_1(1) = 0.6990725
    R_List_1(2) = 0.9320967
    R_List_1(3) = 1.165120
    R_List_1(4) = 1.3981451
    
    ! Input Tabel 2 (Salinity pojok kanan atas)
    S_List_2(1) = 25.0
    S_List_2(2) = 30.0
    S_List_2(3) = 35.0
    S_List_2(4) = 40.0

    ! ==============================================================================
    ! BAGIAN 1: BIKIN TABEL SALINITAS (TOPIK 1)
    ! ==============================================================================
    PRINT *, " "
    PRINT *, "##########################################################################"
    PRINT *, "          BAGIAN 1: TABEL SALINITAS (S)"
    PRINT *, "##########################################################################"
    PRINT *, " "

    DO I = 1, 4
        Val_Target = R_List_1(I) ! Ambil nilai R (0.699..., dll)
        
        PRINT *, "--------------------------------------------------------------------------"
        WRITE(*, '(A, F12.7)') "                           COND. RATIO : ", Val_Target
        PRINT *, "PRESSURE"
        PRINT *, "DECIBARS       0          10          20          30          40"
        PRINT *, "--------------------------------------------------------------------------"

        ! Loop Tekanan 0 - 10000
        DO J = 0, 10
            P_val = REAL(J * 1000)

            ! Loop Suhu
            DO K = 1, 5
                T_val = T_List(K)
                
                ! --- HITUNGAN 1 ---
                rt_val = (((1.0031E-9*T_val - 6.9698E-7)*T_val + 1.104259E-4)*T_val + &
                          2.00564E-2)*T_val + 0.6766097

                C_p = ((3.989E-15*P_val - 6.370E-10)*P_val + 2.070E-5)*P_val
                B_t = (4.464E-4*T_val + 3.426E-2)*T_val + 1.0
                A_t = -3.107E-3*T_val + 0.4215
                Rp = 1.0 + C_p / (B_t + A_t * Val_Target)

                Rt_ratio = Val_Target / (Rp * rt_val)

                R_val = SQRT(ABS(Rt_ratio)) 
                DT = T_val - 15.0
                S_dasar = ((((2.7081*R_val - 7.0261)*R_val + 14.0941)*R_val + &
                          25.3851)*R_val - 0.1692)*R_val + 0.0080
                DS = (DT / (1.0 + 0.0162*DT)) * &
                     (((((-0.0144*R_val + 0.0636)*R_val - 0.0375)*R_val - &
                     0.0066)*R_val - 0.0056)*R_val + 0.0005)
                S_result = S_dasar + DS

                ! Simpan hasil ke string (4 desimal)
                WRITE(str_out(K), '(F10.4)') S_result
            END DO

            ! Cetak baris
            WRITE(*, '(I6, 4X, A12, A12, A12, A12, A12)') &
                  INT(P_val), str_out(1), str_out(2), str_out(3), str_out(4), str_out(5)
        END DO
        PRINT *, " "
    END DO

    ! ==============================================================================
    ! BAGIAN 2: BIKIN TABEL KONDUKTIVITAS 
    ! ==============================================================================
    PRINT *, " "
    PRINT *, " "
    PRINT *, "##########################################################################"
    PRINT *, "          BAGIAN 2: TABEL KONDUKTIVITAS (R)"
    PRINT *, "##########################################################################"
    PRINT *, " "

    DO I = 1, 4
        Val_Target = S_List_2(I) ! Ambil nilai Salinitas (25, 30, dll)
        
        PRINT *, "--------------------------------------------------------------------------"
        WRITE(*, '(A, F4.0)') "                           SALINITY: ", Val_Target
        PRINT *, "PRESSURE"
        PRINT *, "DECIBARS       0          10          20          30          40"
        PRINT *, "--------------------------------------------------------------------------"

        ! Loop Tekanan
        DO J = 0, 10
            P_val = REAL(J * 1000)

            ! Loop Suhu
            DO K = 1, 5
                T_val = T_List(K)
                DT = T_val - 15.0
                
                ! --- HITUNGAN 2 (ITERASI) ---
                RT_guess = SQRT(Val_Target / 35.0)
                
                DO N_iter = 1, 20
                    SI_calc = SAL_F(RT_guess, DT)
                    DS_calc = DSAL_F(RT_guess, DT)
                    DIFF = Val_Target - SI_calc
                    RT_guess = RT_guess + DIFF / DS_calc
                    IF (ABS(DIFF) < 1.0E-5) EXIT
                END DO
                
                RTT = RT35_F(T_val) * RT_guess * RT_guess
                AT = A_poly(T_val)
                BT = B_poly(T_val)
                CP = C_poly(P_val)
                CP = RTT * (CP + BT) 
                BT = BT - RTT * AT
                R_final = SQRT(ABS(BT*BT + 4.0*AT*CP)) - BT
                R_final = 0.5 * R_final / AT

                ! Simpan hasil ke string (6 desimal) 
                WRITE(str_out(K), '(F10.6)') R_final
                idx_dot = INDEX(str_out(K), '.')
                IF (idx_dot > 1) THEN
                    IF (str_out(K)(idx_dot-1:idx_dot-1) .EQ. ' ') THEN
                         str_out(K)(idx_dot-1:idx_dot-1) = '0'
                    END IF
                END IF
            END DO

            ! Cetak baris
            WRITE(*, '(I6, 4X, A12, A12, A12, A12, A12)') &
                  INT(P_val), str_out(1), str_out(2), str_out(3), str_out(4), str_out(5)
        END DO
        PRINT *, " "
    END DO

END PROGRAM Salinity_to_Conductivity_Ratio_Conversion