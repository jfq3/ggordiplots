# ggordiplots 0.4.5.9000
* Resolved issue where gg_envfit(ord, env, scaling = 1) drew arrows and factor centroids that did not match plotted sites (@M-Colley, #20).
* Resolved issue where gg_ordisurf() with choices other than c(1, 2) plotted incorrect contours that still matched choices = c(1, 2) (@M-Colley, #21).
* Resolved issue where gg_ordiplot() failed when groups is a factor with an unused level (@M-Colley, #22).
* Resolved issue where gg_envfit(ord, env, show_factors = TRUE) drew nothing when env holds only factors, and falsely reported that no variable was significant (@M-Colley, #23).
* Resolved issue where gg_ordiplot() on a cca or decorana ordination placed group labels and spider centers at unweighted means while the ellipses were centered at means weighted by the site totals, causing labels and spiders to sit away from the ellipse centers (@M-Colley, #24).
* Fixed issue where ord_labels() gave wrong percentages when the ordination method returns only some of the axes (@M-Colley, #17).

# ggordiplots 0.4.5
* Fixed issue where ord_labels gave wrong percentages when the ordination method returns only some of the axes.

# ggordiplots 0.4.4
* Enabled plotting factors to gg_envfit

# ggordiplots 0.4.3
* Added @aliases ggordiplots-package to ggordiplots.Rd per CRAN request

# ggordiplots 0.4.2

* Initial CRAN submission

# ggordiplots 0.4.1

* Latest version prior to CRAN submission
