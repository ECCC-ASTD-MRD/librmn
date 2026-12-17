! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1983-2026 ECCC

***fonction qqqcall
      integer function qqqcall(extrn,p1,p2,p3,p4,p5,p6,p7,p8,p9,p10,
     % p11,p12,p13,p14,p15,p16,p17,p18,p19,p20,p21,p22,p23,p24,
     % p25,p26,p27,p28,p29,p30,p31,p32,p33,p34,p35,p36,p37,p38,
     %p39,p40,p41)
      external extrn
      integer  extrn
*notes
*     ceci est un morceau ( le reste dans hlp_c) du mecanisme d'appel
*     a une fonction fortran par le biais de pointeurs renvoyes par
*     locf.
*     qqqcall est appele par la fonction c rmtcall
**
      qqqcall=extrn(p1,p2,p3,p4,p5,p6,p7,p8,p9,p10,
     % p11,p12,p13,p14,p15,p16,p17,p18,p19,p20,p21,p22,p23,p24,
     % p25,p26,p27,p28,p29,p30,p31,p32,p33,p34,p35,p36,p37,p38,
     %p39,p40,p41)
      return
      end
