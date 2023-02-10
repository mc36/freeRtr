#!/bin/sh
git tag -d optimize_profiles
git push origin --tags --force
git tag -af optimize_profiles -m "adding tag"
git push origin --tags --force
