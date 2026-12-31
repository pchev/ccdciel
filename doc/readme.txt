
This directory is to receive the standalone HTML documentation.

It is produced by running Jekyll.
Follow the installation steps : https://jekyllrb.com/docs/installation/
Change to the ../docs directory then run:
bundle install

Now every time you want to export the html documentation:
bundle exec jekyll serve --config _config_export.yml
Then run the script MakeDoc.sh in this directory

