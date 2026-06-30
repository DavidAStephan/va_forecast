' OPTIONAL import-intensity adjustment — run BEFORE gva_mapping_eviews.prg.
' Scales import-heavy drivers in place so domestic content tracks your import
' forecast (frozen at base if you skip this). Provide M_AGG (imports forecast).
' PHI = import penetration index (1 at the 2023-24 base; >1 => imports rising).
genr PHI = (M_AGG/(RENT+NONRENT+GOV+INV+DINV+X_RURAL+X_COMM+X_MANUF+X_SERV+X_OTHER)) / 0.1838
' adjusted drivers (rent, government, exports barely move — near-100% domestic):
genr NONRENT = NONRENT * (1 - PHI*0.1802)/0.8198
genr GOV = GOV * (1 - PHI*0.0155)/0.9845
genr INV = INV * (1 - PHI*0.1598)/0.8402
genr DINV = DINV * (1 - PHI*0.7380)/0.2620
genr X_RURAL = X_RURAL * (1 - PHI*0.0137)/0.9863
genr X_MANUF = X_MANUF * (1 - PHI*0.0297)/0.9703
