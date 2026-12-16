# Independent base R arithmetic, generic synthetic fixture only.
stopifnot(all.equal(c(8,8+100-80)/100,c(.08,.28)))
new <- c(16/80,1/20); old <- c(6/20,8/80)
stopifnot(all.equal(sum(new*c(.8,.2)),.17),all.equal(sum(old*c(.2,.8)),.14),
          all.equal(mean(new),.125),all.equal(mean(old),.2))
risk <- c(100,60); event <- c(10,12); competing <- c(30,6)
surv <- c(1,cumprod(1-(event+competing)/risk))[1:2]
stopifnot(all.equal(sum(surv*event/risk),.22),all.equal(1-prod(1-event/risk),.28))
stopifnot(all.equal(1-prod(1-c(10,18)/c(100,90)),.28))
cat("PASS independent base R synthetic bounds, standardization and competing risks\n")
