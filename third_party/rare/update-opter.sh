#!/bin/sh
git pull
git tag -d optimize_profiles
git push origin --tags --force
git tag -af optimize_profiles -m "updating tag"
git push origin --tags --force
