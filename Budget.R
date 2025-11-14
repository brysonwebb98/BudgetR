# FUNCTIONS
clear <- function() {
    if (.Platform$OS.type == "windows") {
        shell("cls")
    }else {
        system("clear")
    }
}

continue <- function() {
  readline(prompt = "Press Enter to continue...")
}

# NO SCIENTIFIC NOTATION
options(scipen = 999)

# START OF THE ASSIGNMENT
clear()
cat("WELCOME TO BRYSONS BUDGET, WHERE YOU CAN LEARN HOW TO SAVE MONEY!\n\n")
continue()

start_budget <- TRUE

while (start_budget){
    amount_to_live <- 0
    financials <- c()

    clear()
    name <- readline(prompt = "What is your name? ")

    clear()
    income <- as.integer(readline(prompt = "What is your monthly income? "))
    financials["Monthly Income"] <- income

    amount_to_live <- income
    cat("\nBefore expenses you have $", amount_to_live, " to live off of monthly!\n", sep = "")
    continue()

    clear()
    rent_amount <- as.integer(readline(prompt = "How much do you pay for housing? "))
    amount_to_live <- amount_to_live - rent_amount
    cat("\nAfter housing you have $", amount_to_live, " to live off of monthly!\n", sep = "")
    financials["Rent Budget"] <- rent_amount
    continue()

    clear()
    food_amount <- as.integer(readline(prompt = "How much do you spend on food monthly? "))
    amount_to_live <- amount_to_live - food_amount
    cat("\nAfter food you have $", amount_to_live, " to live off of monthly!\n", sep = "")
    financials["Food Budget"] <- food_amount
    continue()

    clear()
    gas_amount <- as.integer(readline(prompt = "How much do you spend on gas monthly? "))
    amount_to_live <- amount_to_live - gas_amount
    cat("\nAfter gas you have $", amount_to_live, " to live off of monthly!\n", sep = "")
    financials["Gas Budget"] <- gas_amount
    continue()

    clear()
    entertainment <- as.integer(readline(prompt = "How much do you want to budget for entertainment? "))
    amount_to_live <- amount_to_live - entertainment
    cat("\nAfter entertainment you have $", amount_to_live, " to live off of monthly!\n", sep = "")
    financials["Entertainment Budget"] <- entertainment
    continue()

    if (amount_to_live < 0) {
        clear()
        cat("Oh no! Your expenses are $", amount_to_live, " MORE than your income.\n", "Lets adjust your budget and try again.\n\n", sep = "")
        continue()
        next
    }

    if (amount_to_live > 0) {
        financials["Savings"] <- amount_to_live
    } else {
        financials["Savings"] <- 0
    }  

    budget_df <- data.frame(
        Category = names(financials),
        Amount = as.numeric(financials)
    )

    clear()
    cat("BELOW IS YOUR BUDGET:\n\n")
    print(budget_df)
    cat("\n")

    while (TRUE) {
        summary <- toupper(readline(prompt = "\nDOES THE INFORMATION ABOVE LOOK GOOD TO YOU?  (Y/N) "))

        if (summary == "Y"){
            cat("\nPerfect,", name, "! Thanks for using the Bryson Budget! Get Ready for Your Charts.\n")
            continue()

            income_val <- as.numeric(financials["Monthly Income"])
            expenses <- financials[names(financials) != "Monthly Income"]

            clear()
            cat("\nYou have saved $", amount_to_live, " monthly after all expenses!\n", sep = "")
            labels <- paste(names(expenses), ": $", expenses, sep ="")
            par(mar = c(5,5,5,5))
            pie(expenses, labels=labels, main = paste(name, "'s Monthly Budget"), cex = 0.8)
            continue()
            clear()

            if (financials["Savings"] > 0){
                readline(prompt = "Press Enter to See How Much Money You Will Save in 5, 10, 15 & 20 Years!")
                oneYear <- financials["Savings"] * 12
                fiveYear <- oneYear * 5
                tenYear <- oneYear * 10
                fifteenYear <- oneYear * 15
                twentyYear <- oneYear * 20
                barData <- c(oneYear, fiveYear, tenYear, fifteenYear, twentyYear)
                years <- c("1 Year", "5 Years", "10 Years", "15 Years", "20 Years")
                xlab <- "Total Years"
                ylab <- "Total Savings"

                barplot(
                    barData, 
                    names.arg = years, 
                    xlab = xlab, 
                    ylab = ylab, 
                    main = "TOTAL SAVINGS CHART")
            }
            else {
                cat("Thank you for joining us today for the Bryson Budget. Feel free to adjust your budget to meet your goals next time.")
            }
                
            outfile <- "budgetFile.csv"
            cat("Category,Amount\n", file = outfile)

            for (item in names(financials)) {
                cat(item, ",", financials[item], "\n", file = outfile, append = TRUE, sep = "")
            }
            start_budget <- FALSE
            break
        }   else if (summary == "N"){
            readline(prompt = paste("No problem! Lets start over again", name, "! Press Enter to Continue."))
            start_budget <- TRUE
            break
        }
        else {
            cat("\nPlease enter Y or N only.")
        }
    }
}

