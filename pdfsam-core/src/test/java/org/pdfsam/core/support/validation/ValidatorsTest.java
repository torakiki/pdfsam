/*
 * This file is part of the PDF Split And Merge source code
 * Created on 26/ott/2013
 * Copyright 2017 by Sober Lemur S.r.l. (info@soberlemur.com).
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */
package org.pdfsam.core.support.validation;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.pdfsam.model.io.FileType;

import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.pdfsam.core.support.validation.Validators.and;
import static org.pdfsam.core.support.validation.Validators.not;

public class ValidatorsTest {

    @Test
    public void negateValidator() {
        Validator<String> victim = Validators.nonBlank();
        assertTrue(victim.isValid("dads"));
        assertFalse(victim.isValid(" "));
        assertFalse(not(victim).isValid("dads"));
        assertTrue(not(victim).isValid(" "));
    }

    @Test
    public void existingDirectoryRejectsInvalidPath() {
        Validator<String> victim = Validators.existingDirectory();
        assertFalse(victim.isValid("invalid\0dir"));
    }

    @Test
    public void existingDirectoryRequiresExistingDirectory(@TempDir Path folder) {
        Validator<String> victim = Validators.existingDirectory();
        assertTrue(victim.isValid(folder.toString()));
        assertFalse(victim.isValid(folder.resolve("missing").toString()));
    }

    @Test
    public void validPathRejectsInvalidInput() {
        Validator<String> victim = Validators.validPath();
        assertFalse(victim.isValid("invalid\0path"));
        assertFalse(victim.isValid(""));
        assertFalse(victim.isValid(" "));
        assertFalse(victim.isValid(null));
    }

    @Test
    public void validPathAcceptsNonExistingPath(@TempDir Path folder) {
        Validator<String> victim = Validators.validPath();
        assertTrue(victim.isValid(folder.resolve("output.pdf").toString()));
    }

    @Test
    public void validPathComposesWithFileType(@TempDir Path folder) {
        Validator<String> victim = and(Validators.validPath(), Validators.fileType(FileType.PDF, false));
        assertFalse(victim.isValid("invalid\0file.pdf"));
        assertFalse(victim.isValid(folder.resolve("output.txt").toString()));
        assertTrue(victim.isValid(folder.resolve("output.pdf").toString()));
    }

    @Test
    public void andValidator() {
        Validator<String> first = Validators.nonBlank();
        Validator<String> second = Validators.positiveInteger();
        assertTrue(first.isValid("dads"));
        assertFalse(first.isValid(" "));
        assertTrue(second.isValid("10"));
        assertFalse(second.isValid("-10"));
        assertFalse(and(first, second).isValid(" "));
        assertFalse(and(first, second).isValid("dads"));
        assertTrue(and(first, second).isValid("10"));
        assertFalse(and(first, second).isValid("-10"));
    }
}
