#Previous dataset (before removing roads and without 92)
xls<-xlsx::read.xlsx("MSASprawl_all_fnc.xlsx", sheetName = "MSASprawl_all_fnc")
#subset to indices
#X0<-xls[,34:43]
#X0$B76<-xls[,"sprawl_1976"] #Add Burchfield index
#Round Pop to thousands
#X0$Pop76<-round(X0$Pop76/1000)
#X0$Pop16<-round(X0$Pop16/1000)
#Re-arrange order
#X<-X0[,c("Pop16","Pop76","D16","D76","P16","P76","S16","S76","B76")]
