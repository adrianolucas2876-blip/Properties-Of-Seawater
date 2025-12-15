program spesific_heat
implicit none

! Deklarasi Variabel
integer :: i, m
real :: P0(100), S(100), T(100), SH(100)
real :: A0, B0, C0, A1, B1, C1, A2, B2, C2, D2, E2, F2
real :: SR, P
real :: CP0, CP1, CP2

! Input Jumlah data secara manual
print*, 'Masukkan jumlah data (maks 100):'
read*, m

! Input Variabel secara manual
do i=1, m
    print*, 'Data ke-', i
    print*, ' Masukkan Preassure(decibar): '
    read*, P0(i)
    print*, ' Masukkan Salinity: '
    read*, S(i)
    print*, ' Masukkan Temperature: '
    read*, T(i)
enddo

! Perhitungan untuk mencari spesific heat
do i = 1, m
    P = P0(i) / 10.0
    SR = SQRT(ABS(S(i)))

    A0 = - 7.643575 + (-1.38385E-3*T(i) + 0.1072763)*T(i)
    B0 = 0.1770383 + (5.148E-5*T(i) - 4.07718E-3)*T(i)
    C0 = 4217.4 + (((2.093236E-5*T(i) - 2.654387E-3)*T(i) + 0.1412855)*T(i) - 3.720283)*T(i)

    CP0 = C0 + A0*S(i) + B0*SR*S(i)

    A1 = (- 0.49592 + ((((1.7168E-8*T(i) + 2.0357E-6)*T(i) - 3.13885E-4)*T(i) + 1.45747E-2)*T(i)))*P 
    B1 = (2.4931E-4 + ((((2.2956E-11*T(i)-4.0027E-9)*T(i) + 2.87533E-7)*T(i)- 1.08645E-5)*T(i)))*P*P
    C1 = (- 5.422E-8 + (((6.136E-13*T(i) - 6.5637E-11)*T(i) + 2.6380E-9)*T(i)))*P*P*P

    CP1 = A1 + B1 + C1

    A2 = (4.9247E-3 + ((((-2.9179E-10*T(i) + 2.5941E-8)*T(i) + 9.802E-7)*T(i) - 1.28315E-4)*T(i)))*S(i)
    B2 = (- 1.2331E-4 + ((3.122E-8*T(i) - 1.517E-6)*T(i)))*SR*S(i)
    C2 = (- 2.9558E-6 + (((1.8448E-11*T(i) - 2.3905E-9)*T(i) + 1.17054E-7)*T(i)))*S(i)
    D2 = (9.971E-8)*SR*S(i)
    E2 = (5.540E-10 + ((3.513E-13*T(i) - 1.7682E-11)*T(i)))*S(i)
    F2 = (- 1.4300E-12)*T(i)*SR*S(i)

    CP2 = ((A2 + B2)*P + (C2 + D2)*P*P + (E2 + F2)*P*P*P)

    SH(i) = CP0 + CP1 + CP2
enddo

! Output matriks dan Cetak Hasil
print*, '============================================================'
print*, ' Pressure      Salinity        Temperature     CP Sea Water '
print*, '------------------------------------------------------------'

do i = 1, m
    write(*,'(F10.2,7X,F6.2,10X,F6.2,10X,F10.3)') P0(i), S(i), T(i), SH(i)
enddo

print*, '============================================================'

end program spesific_heat 

    