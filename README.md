# octoflushow

[Live site on flu-crew.org](https://flu-crew.org/)

## Installation

The source code for the app is available on github and can be installed with `devtools`:

```
devtools::install_github("flu-crew/octoflushow", auth_token="yourtokenhere")

octoflushow::launch_app()
```

or 

```
devtools::document()
devtools::install()
octoflushow::launch_app()
```

Ensure that the below package versions are installed. Different versions can have unexpected interactions/bugs.

```
package_url <- "https://cran.r-project.org/src/contrib/Archive/ggplot2/ggplot2_3.4.0.tar.gz"
install.packages(package_url, repos = NULL, type = "source")

package_url <- "https://cran.r-project.org/src/contrib/Archive/cowplot/cowplot_1.1.1.tar.gz"
install.packages(package_url, repos = NULL, type = "source")

package_url <- "https://cran.r-project.org/src/contrib/Archive/DT/DT_0.32.tar.gz"
install.packages(package_url, repos = NULL, type = "source")
```

## Updating reference file using octofludb
Note - file should be a Windows (CRLF) unicode (UTF-8) text file
```
octofludb report masterlist > inst/app-data/A0_Master_List.tab
```

## Updating octoflushow on AWS

```
cd github/octoflushow   # This will probably be in a github folder, somewhere in home directory
git pull
sudo R
```

From within the R environment
```
devtools::install()
# When it asks if you want to update packages, choose "none" (3).

# Check if it installed correctly
octoflushow::launch_app()
#ctrl-d to stop 
```

From back in the shell

```
sudo systemctl restart shiny-server
```

Check the website address see if site is working.

