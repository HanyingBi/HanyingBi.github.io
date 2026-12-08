# Run from this folder at or before the delete_by date. Deletes raw data and review copies.
if(dir.exists('data/youtube')) unlink('data/youtube',recursive=TRUE,force=TRUE)
message('Private data/youtube removed if present. Delete any extra copies and backups too.')
